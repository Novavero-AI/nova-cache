{-# LANGUAGE CPP #-}

-- | NAR (Nix ARchive) binary format serialization and deserialization.
--
-- NAR is a deterministic archive format used by Nix. All strings are
-- length-prefixed and padded to 8-byte alignment. The grammar is:
--
-- @
-- archive   ::= "nix-archive-1" node
-- node      ::= "(" "type" ("regular" regular | "symlink" symlink | "directory" directory) ")"
-- regular   ::= ["executable" ""] "contents" STRING
-- symlink   ::= "target" STRING
-- directory ::= (entry)*
-- entry     ::= "entry" "(" "name" STRING "node" node ")"
-- @
--
-- Entry names and symlink targets are raw byte strings: the format
-- imposes no text encoding on them, and upstream carries them verbatim.
--
-- Parsing is the whole-input instantiation of the incremental machine
-- in "NovaCache.NAR.Stream", and serialisation draws on that module's
-- wire vocabulary - the grammar exists once.  To serialise a tree
-- without holding file contents in memory, see 'withNarSource'.
module NovaCache.NAR
  ( NarEntry (..),
    serialise,
    deserialise,
    isWindowsHazardName,
    narHash,
    serialiseFromPath,
    serialiseFromPathWith,
    serialiseFromPathOpts,
    withNarSource,
    withNarSourceOpts,
    NarWalkError (..),
    WalkAccess (..),
    SerialiseOptions (..),
    defaultSerialiseOptions,
    ExecBitResolver,
    defaultExecBitResolver,
    CaseHack (..),
    defaultCaseHack,
    caseHackSuffix,
  )
where

import Control.Exception (Exception (displayException), IOException, SomeException, bracket, bracketOnError, catch, finally, mask, throwIO, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sort, sortBy)
import Data.Ord (comparing)
import Data.Word (Word64)
import qualified NovaCache.Hash as Hash
import NovaCache.NAR.Stream
  ( NarEvent (..),
    NarStep (..),
    isWindowsHazardName,
    narMaxDepth,
    narPad,
    narPadOf,
    narStream,
    tokContents,
    tokDirectory,
    tokEntry,
    tokExecutable,
    tokLParen,
    tokMagic,
    tokName,
    tokNode,
    tokRParen,
    tokRegular,
    tokSymlink,
    tokTarget,
    tokType,
  )
import System.Directory.OsPath (getSymbolicLinkTarget, listDirectory)
import System.IO.Error (annotateIOError)
import qualified System.Info
import System.OsPath (OsPath, decodeFS, encodeFS, (</>))
import qualified System.OsPath as OP
#ifdef mingw32_HOST_OS
import Data.Bits ((.|.))
import Data.List (isPrefixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.IO.SubSystem (IoSubSystem (..), ioSubSystem)
import System.Directory.OsPath (doesDirectoryExist, executable, getPermissions, pathIsSymbolicLink)
import System.IO (Handle, hClose, hFileSize)
import System.Win32.File (closeHandle, createFile_NoRetry, fILE_ATTRIBUTE_NORMAL, fILE_FLAG_OVERLAPPED, fILE_SHARE_READ, fILE_SHARE_WRITE, gENERIC_READ, oPEN_EXISTING)
import System.Win32.Info (getFullPathName)
import System.Win32.Types (hANDLEToHandle)
#else
import qualified Data.ByteString.Char8 as BS8
import System.IO (Handle, hClose, hFileSize, latin1)
import qualified System.Posix.Files as Posix
import qualified System.Posix.Files.ByteString as PosixBytes
import qualified System.Posix.IO.ByteString as PosixIO
#endif

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

-- | A node in the NAR tree.
data NarEntry
  = -- | Regular file: executable flag and contents.
    NarRegular !Bool !ByteString
  | -- | Symbolic link: target path, as the raw bytes the archive
    -- carries.
    NarSymlink !ByteString
  | -- | Directory: list of (name, entry) pairs.  Names are the raw
    -- bytes the archive carries; they must be unique, the serializer
    -- sorts them bytewise, and 'deserialise' rejects duplicate or
    -- out-of-order names.
    NarDirectory ![(ByteString, NarEntry)]
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Serialization (pure Builder pipeline)
-- ---------------------------------------------------------------------------

-- | Serialise a 'NarEntry' to NAR binary format.  Any tree serialises,
-- including one 'deserialise' refuses: a name the grammar refuses, a
-- name, a symlink target or a nesting past the limits
-- "NovaCache.NAR.Stream" holds archives to, or a symlink target that
-- is empty or holds NUL.
serialise :: NarEntry -> ByteString
serialise = BL.toStrict . B.toLazyByteString . buildArchive

-- | Build the full NAR archive: magic header followed by the root node.
buildArchive :: NarEntry -> B.Builder
buildArchive entry = narStr tokMagic <> buildNode entry

-- | Build a NAR node.
buildNode :: NarEntry -> B.Builder
buildNode (NarRegular isExec contents) =
  narStr tokLParen
    <> narStr tokType
    <> narStr tokRegular
    <> execFlag isExec
    <> narStr tokContents
    <> narStr contents
    <> narStr tokRParen
buildNode (NarSymlink target) =
  narStr tokLParen
    <> narStr tokType
    <> narStr tokSymlink
    <> narStr tokTarget
    <> narStr target
    <> narStr tokRParen
buildNode (NarDirectory entries) =
  narStr tokLParen
    <> narStr tokType
    <> narStr tokDirectory
    <> foldMap buildDirEntry (sortBy (comparing fst) entries)
    <> narStr tokRParen

-- | Emit the executable flag tokens if the file is executable.
execFlag :: Bool -> B.Builder
execFlag True = narStr tokExecutable <> narStr BS.empty
execFlag False = mempty

-- | Build a single directory entry: @"entry" "(" "name" \<n\> "node" \<node\> ")"@.
buildDirEntry :: (ByteString, NarEntry) -> B.Builder
buildDirEntry (entryName, entry) =
  narStr tokEntry
    <> narStr tokLParen
    <> narStr tokName
    <> narStr entryName
    <> narStr tokNode
    <> buildNode entry
    <> narStr tokRParen

-- | Write a length-prefixed, 8-byte-padded bytestring to the Builder.
narStr :: ByteString -> B.Builder
narStr bs =
  B.word64LE (fromIntegral len)
    <> B.byteString bs
    <> B.byteString (BS.replicate padLen 0)
  where
    len = BS.length bs
    padLen = narPad len

-- ---------------------------------------------------------------------------
-- Deserialization (the streaming machine, driven over the whole input)
-- ---------------------------------------------------------------------------

-- | Deserialise NAR binary format to a 'NarEntry'.
--
-- Drives 'narStream' over the whole input, folding its events back
-- into a tree, so it accepts exactly the archives that parser accepts,
-- limits included.  Contents events are slices of the input, so
-- single-chunk files rebuild by sharing, not copying.
deserialise :: ByteString -> Either String NarEntry
deserialise input = drive True narStream [] Nothing
  where
    drive !firstFeed step !stack !root = case step of
      NarFail err -> Left err
      NarDone () -> case (stack, root) of
        ([], Just entry) -> Right entry
        _ -> Left malformedEventStream
      NarYield event continue -> do
        (stackNext, rootNext) <- applyEvent event stack root
        drive firstFeed continue stackNext rootNext
      NarAwait continue
        | firstFeed -> drive False (continue input) stack root
        | otherwise -> drive False (continue BS.empty) stack root

-- | One frame of the event fold in 'deserialise': the construct
-- enclosing the node currently being built.
data BuildFrame
  = -- | A regular file: executable flag and reversed contents slices.
    FrameRegular !Bool ![ByteString]
  | -- | A directory: completed children, reversed.
    FrameDirectory ![(ByteString, NarEntry)]
  | -- | A directory entry: its name, then its node once complete.
    FrameEntry !ByteString !(Maybe NarEntry)

-- | Apply one event to the frame stack.  The machine already validated
-- the grammar, so the mismatch arms are unreachable through
-- 'narStream'; they fail closed rather than building partially.
applyEvent :: NarEvent -> [BuildFrame] -> Maybe NarEntry -> Either String ([BuildFrame], Maybe NarEntry)
applyEvent event stack root = case (event, stack) of
  (EventRegularBegin isExec _declaredSize, _) ->
    Right (FrameRegular isExec [] : stack, root)
  (EventRegularChunk slice, FrameRegular isExec chunks : rest) ->
    Right (FrameRegular isExec (slice : chunks) : rest, root)
  (EventRegularEnd, FrameRegular isExec chunks : rest) ->
    complete (NarRegular isExec (BS.concat (reverse chunks))) rest
  (EventSymlink target, _) ->
    complete (NarSymlink target) stack
  (EventDirectoryBegin, _) ->
    Right (FrameDirectory [] : stack, root)
  (EventEntryBegin entryName, _) ->
    Right (FrameEntry entryName Nothing : stack, root)
  (EventEntryEnd, FrameEntry entryName (Just entry) : FrameDirectory entriesRev : rest) ->
    Right (FrameDirectory ((entryName, entry) : entriesRev) : rest, root)
  (EventDirectoryEnd, FrameDirectory entriesRev : rest) ->
    complete (NarDirectory (reverse entriesRev)) rest
  _ -> Left malformedEventStream
  where
    complete entry remaining = case remaining of
      [] -> case root of
        Nothing -> Right ([], Just entry)
        Just _ -> Left malformedEventStream
      FrameEntry entryName Nothing : rest ->
        Right (FrameEntry entryName (Just entry) : rest, root)
      _ -> Left malformedEventStream

malformedEventStream :: String
malformedEventStream = "malformed NAR event stream"

-- ---------------------------------------------------------------------------
-- Hashing
-- ---------------------------------------------------------------------------

-- | SHA-256 hash of the NAR serialization. Pure composition.
narHash :: NarEntry -> Hash.NixHash
narHash = Hash.hashBytes . serialise

-- ---------------------------------------------------------------------------
-- Walk failures
-- ---------------------------------------------------------------------------

-- | A filesystem access the walk makes on an entry.
data WalkAccess
  = -- | Reading the entry's own status, without following a symlink
    -- (@lstat@ on POSIX), for its type.
    WalkStatus
  | -- | Reading a symlink's target (@readlink@ on POSIX).
    WalkReadLink
  | -- | Listing a directory's entries.
    WalkListDirectory
  | -- | Opening a regular file and reading its size and contents.
    WalkReadFile
  deriving (Eq, Show)

-- | A filesystem access that failed while a tree was walked for
-- serialisation: which access, on which entry, and the 'IOException'
-- it raised, so a caller can tell an unreadable file from an
-- unlistable directory without parsing GHC's text.
--
-- Refusals the walk raises itself rather than an access raising them
-- (an entry of a type a NAR cannot hold, a case-hack name collision, a
-- file that ends before the size its open reported) stay 'IOException's.  The
-- 'ExecBitResolver' runs outside these accesses, since a caller's
-- resolver may throw anything, so what a resolver throws arrives as
-- thrown; that includes the status read 'defaultExecBitResolver'
-- makes.
data NarWalkError = NarWalkError
  { -- | The access that failed.
    nweAccess :: !WalkAccess,
    -- | The entry it failed on: the root as given, extended by the
    -- on-disk name of each entry below it (under 'CaseHackEnabled',
    -- the suffixed spelling the walk was reading).  The same
    -- 'decodeFS' rendering an 'ExecBitResolver' receives, so
    -- 'encodeFS' recovers its exact bytes.
    nwePath :: !FilePath,
    -- | What the access raised.
    nweCause :: !IOException
  }
  deriving (Eq, Show)

-- | Rendered as GHC renders an 'IOException', with the walk's access
-- standing in for the location: @\/d\/tree\/sub: listing directory:
-- permission denied (Permission denied)@.
instance Exception NarWalkError where
  displayException (NarWalkError access path cause) =
    displayException (annotateIOError cause (accessLabel access) Nothing (Just path))

-- | The location each access takes in the rendering of a t'NarWalkError'.
accessLabel :: WalkAccess -> String
accessLabel access = case access of
  WalkStatus -> "reading status"
  WalkReadLink -> "reading symlink target"
  WalkListDirectory -> "listing directory"
  WalkReadFile -> "reading file"

-- | Run one access of the walk on an entry, raising the 'IOException'
-- it throws as a t'NarWalkError'.  Nothing else is caught, so an
-- asynchronous exception passes through as itself.
accessing :: WalkAccess -> OsPath -> IO a -> IO a
accessing access path action = action `catch` failed
  where
    failed :: IOException -> IO b
    failed cause = do
      shownPath <- decodeFS path
      throwIO (NarWalkError access shownPath cause)

-- ---------------------------------------------------------------------------
-- Filesystem to NarEntry (IO boundary)
-- ---------------------------------------------------------------------------

-- | Whether the serialiser strips upstream's case-hack suffix from
-- on-disk names.  A case-folding store filesystem cannot hold two
-- sibling names differing only by case, so an extractor there
-- materializes the second with a reversible suffix; serialisation must
-- strip it for the tree to reproduce its original NAR bytes.
data CaseHack = CaseHackEnabled | CaseHackDisabled
  deriving (Eq, Show)

-- | The platform default 'serialiseFromPath' uses: enabled where the
-- store filesystem folds case (Windows NTFS, default macOS APFS),
-- disabled elsewhere - a Linux file legitimately named with the suffix
-- must serialise verbatim.  Matches upstream's use-case-hack defaults.
defaultCaseHack :: CaseHack
defaultCaseHack = case System.Info.os of
  "mingw32" -> CaseHackEnabled
  "darwin" -> CaseHackEnabled
  _ -> CaseHackDisabled

-- | Upstream's reversible collision suffix (its @caseHackSuffix@): an
-- extractor appends @~nix~case~hack~<N>@ to a sibling whose name
-- case-folds onto an earlier one, and serialisation strips from the
-- suffix onward to recover the NAR name.  Bytes, matching the entry
-- names it marks.
caseHackSuffix :: ByteString
caseHackSuffix = "~nix~case~hack~"

-- | Answers "is this file executable" for one regular file during a
-- walk.  Called with the platform-native ON-DISK path - under
-- 'CaseHackEnabled' that is the suffixed spelling the walk is
-- reading, not the stripped NAR entry name - and the answer lands
-- verbatim in the entry's (or stream's) executable flag.  Lets a
-- store that models the bit outside POSIX permissions (an NTFS
-- alternate data stream, a sidecar, a database) serialise correct
-- NAR bytes in the same walk, streaming included.
--
-- The path is the walk's own 'decodeFS' rendering: pass it to any
-- 'FilePath'-taking API as-is; 'encodeFS' it first to compare raw
-- bytes, since a non-UTF-8 name arrives with surrogate escapes.
type ExecBitResolver = FilePath -> IO Bool

#ifdef mingw32_HOST_OS

-- | The stock resolver on Windows: 'getPermissions', which answers
-- from the file extension - the platform has no mode bit to read.
defaultExecBitResolver :: ExecBitResolver
defaultExecBitResolver path = executable <$> (getPermissions =<< encodeFS path)

#else

-- | The stock resolver on POSIX: the owner-execute bit of the file's
-- own mode, as upstream's dump reads it (@st_mode & S_IXUSR@).  Not
-- 'System.Directory.OsPath.getPermissions', which answers from
-- @access(2)@ - what the CALLING PROCESS may do - and so diverges for
-- root (any execute bit reads as executable), ACLs, and files the
-- caller does not own; the flag lands in NAR bytes, so that
-- divergence moves a hash.
defaultExecBitResolver :: ExecBitResolver
defaultExecBitResolver path = do
  status <- Posix.getSymbolicLinkStatus path
  pure (Posix.intersectFileModes (Posix.fileMode status) Posix.ownerExecuteMode /= Posix.nullFileMode)

#endif

-- | How a tree is read for serialisation: the case-hack mode and the
-- executable-bit source.
data SerialiseOptions = SerialiseOptions
  { -- | Directory-name case-hack resolution (see 'CaseHack').
    soCaseHack :: !CaseHack,
    -- | Where a regular file's executable flag comes from.
    soExecBit :: !ExecBitResolver
  }

-- | 'defaultCaseHack' and 'defaultExecBitResolver': with these,
-- 'serialiseFromPathOpts' is exactly 'serialiseFromPath'.
defaultSerialiseOptions :: SerialiseOptions
defaultSerialiseOptions =
  SerialiseOptions
    { soCaseHack = defaultCaseHack,
      soExecBit = defaultExecBitResolver
    }

-- | Walk a filesystem path and build a 'NarEntry' under
-- 'defaultCaseHack'.
--
-- This is the module's IO boundary: the platform-native walk
-- classifies each path as regular file, directory, or symlink and
-- delegates to pure constructors.  Any other type (a FIFO, a socket, a
-- device) is refused with the 'IOException' @file \'\<path\>\' has an
-- unsupported type@, as upstream's dump refuses it.  So is an entry
-- 'narMaxDepth' levels below the root, before its status is read, with
-- @path \'\<path\>\' exceeds maximum NAR directory depth of 64@, as
-- upstream's dump refuses it and as no parser here would accept its
-- archive.  A regular file is read for exactly the size its open
-- reports, and refused if it ends early.  A failure of an access
-- 'WalkAccess' names throws t'NarWalkError'.
serialiseFromPath :: FilePath -> IO NarEntry
serialiseFromPath = serialiseFromPathOpts defaultSerialiseOptions

-- | 'serialiseFromPath' with the case-hack mode explicit, for callers
-- and tests that need behavior independent of the host platform.
serialiseFromPathWith :: CaseHack -> FilePath -> IO NarEntry
serialiseFromPathWith mode = serialiseFromPathOpts defaultSerialiseOptions {soCaseHack = mode}

-- | 'serialiseFromPath' with every knob explicit.
serialiseFromPathOpts :: SerialiseOptions -> FilePath -> IO NarEntry
serialiseFromPathOpts opts path = walkPath opts 0 =<< encodeFS path

-- | Walk one platform-native path at the given depth below the root.
-- The walk runs on 'OsPath' so child names reach the archive byte-true
-- ('osPathBytes'); only the root enters as 'FilePath', and the root's
-- own name never appears in a NAR.
walkPath :: SerialiseOptions -> Int -> OsPath -> IO NarEntry
walkPath opts depth path
  | depth >= narMaxDepth = tooDeep path
  | otherwise = do
      kind <- entryType path
      case kind of
        RegularEntry -> buildRegularFile (soExecBit opts) path
        DirectoryEntry -> buildDirectory opts depth path
        SymlinkEntry -> NarSymlink <$> (symlinkTargetBytes =<< accessing WalkReadLink path (getSymbolicLinkTarget path))
        UnsupportedEntry -> unsupportedType path

-- | An entry's type as the walk reads it: one of the three a NAR holds,
-- or any other (a FIFO, a socket, a device).
data EntryType
  = RegularEntry
  | DirectoryEntry
  | SymlinkEntry
  | UnsupportedEntry

-- | Read an entry's type without following a symlink.  On POSIX this
-- is one @lstat@, classified by its file mode as upstream's dump
-- classifies it: @S_ISREG@, @S_ISDIR@, @S_ISLNK@, and any other type
-- unsupported.
entryType :: OsPath -> IO EntryType
#ifdef mingw32_HOST_OS
-- Windows has no file mode.  The directory package reads any reparse
-- point as a link and anything that is neither a link nor a directory
-- as a file, so no entry reads as unsupported here; a reparse point
-- that is not a symlink or a junction fails its target read instead.
entryType path = accessing WalkStatus path $ do
  isSym <- pathIsSymbolicLink path
  if isSym
    then pure SymlinkEntry
    else do
      isDir <- doesDirectoryExist path
      pure (if isDir then DirectoryEntry else RegularEntry)
#else
-- The status read takes the path's raw bytes ('osPathBytes' is exact
-- on POSIX), as the directory package's own reads do, so no text
-- decoding stands between the walk's path and the lstat.
entryType path = do
  pathBytes <- osPathBytes path
  typeOf <$> accessing WalkStatus path (PosixBytes.getSymbolicLinkStatus pathBytes)
  where
    typeOf status
      | Posix.isRegularFile status = RegularEntry
      | Posix.isDirectory status = DirectoryEntry
      | Posix.isSymbolicLink status = SymlinkEntry
      | otherwise = UnsupportedEntry
#endif

-- | Refuse an entry of a type a NAR cannot hold, in upstream's words.
-- Archiving it as any type a NAR holds would change the archive and
-- its hash.
unsupportedType :: OsPath -> IO a
unsupportedType path = do
  shownPath <- decodeFS path
  fail ("file '" ++ shownPath ++ "' has an unsupported type")

-- | Refuse an entry 'narMaxDepth' levels below the root, in upstream's
-- words: its archive would not parse.
tooDeep :: OsPath -> IO a
tooDeep path = do
  shownPath <- decodeFS path
  fail ("path '" ++ shownPath ++ "' exceeds maximum NAR directory depth of " ++ show narMaxDepth)

-- | Build a directory entry at the given depth by recursively walking
-- children.
buildDirectory :: SerialiseOptions -> Int -> OsPath -> IO NarEntry
buildDirectory opts depth path = do
  resolved <- resolvedDirEntries (soCaseHack opts) path
  NarDirectory <$> traverse walkChild resolved
  where
    walkChild (entryName, diskName) = do
      entry <- walkPath opts (depth + 1) (path </> diskName)
      pure (entryName, entry)

-- | A directory's children as (NAR name, on-disk name) pairs under the
-- case-hack mode.  Under 'CaseHackEnabled', each on-disk name is
-- stripped of the case-hack suffix and entries are ordered by the
-- STRIPPED name (the NAR name); two on-disk names stripping to the
-- same entry name fail loudly, as upstream's serialiser does -
-- continuing would emit an archive with duplicate entries no parser
-- accepts.
resolvedDirEntries :: CaseHack -> OsPath -> IO [(ByteString, OsPath)]
resolvedDirEntries mode path = do
  names <- sort <$> accessing WalkListDirectory path (listDirectory path)
  named <- traverse withNameBytes names
  case unhackedDirNames mode named of
    Left (collidedA, collidedB) -> do
      pathA <- decodeFS (path </> collidedA)
      pathB <- decodeFS (path </> collidedB)
      fail
        ( "serialiseFromPath: file name collision between '"
            ++ pathA
            ++ "' and '"
            ++ pathB
            ++ "' after case-hack stripping"
        )
    Right resolved -> pure resolved
  where
    withNameBytes diskName = do
      nameBytes <- osPathBytes diskName
      pure (nameBytes, diskName)

-- | Resolve (NAR name, on-disk name) pairs for a directory's children.
-- Under 'CaseHackDisabled' pairs pass through verbatim (serialisation
-- sorts at emit).  Under 'CaseHackEnabled' the case-hack suffix is
-- stripped from each NAR name and pairs are re-sorted by the stripped
-- bytes; @Left@ carries the first pair of disk names whose stripped
-- entry names coincide.
unhackedDirNames :: CaseHack -> [(ByteString, OsPath)] -> Either (OsPath, OsPath) [(ByteString, OsPath)]
unhackedDirNames CaseHackDisabled named = Right named
unhackedDirNames CaseHackEnabled named =
  detectCollision (sortBy (comparing fst) (map resolve named))
  where
    resolve (nameBytes, diskName) =
      let (unhacked, rest) = BS.breakSubstring caseHackSuffix nameBytes
       in if BS.null rest
            then (nameBytes, diskName)
            else (unhacked, diskName)
    detectCollision resolved =
      case [ (diskA, diskB)
           | ((entryA, diskA), (entryB, diskB)) <- zip resolved (drop 1 resolved),
             entryA == entryB
           ] of
        ((diskA, diskB) : _) -> Left (diskA, diskB)
        [] -> Right resolved

-- | Build a regular file entry, checking the executable bit.  The bit is
-- read before the contents, as the streaming walk's plan reads it.
buildRegularFile :: ExecBitResolver -> OsPath -> IO NarEntry
buildRegularFile resolver path = do
  isExec <- resolveExecBit resolver path
  contents <- readFileBytes path
  pure (NarRegular isExec contents)

-- | Open a regular file the walk classified, for reading.  On POSIX the
-- open does not follow a symlink in the file's own place, as upstream's
-- dump's does not (@O_NOFOLLOW@ at 2.24.9, @openFileEnsureBeneathNoSymlinks@
-- at 2.36.0, in posix-source-accessor.cc), so an entry replaced by a
-- symlink after its @lstat@ is refused here, and one replaced by another
-- type that is not a regular file is refused by the size read after it,
-- which 'hFileSize' refuses on such a handle.  Upstream also refuses a
-- symlink among the file's ancestors; this open follows one, so a
-- directory swapped for a symlink after the walk listed it is still
-- followed.  The open does not block, so a FIFO swapped in does not wait
-- for a writer.  On Windows the file is opened as named, through
-- CreateFileW with the access, sharing and path spelling @base@'s open
-- uses for a read, so a refusal keeps Windows' own reason: @base@ reports
-- every error but the few it maps as @EINVAL@, a file antivirus software
-- blocks among them.
openWalkedFile :: OsPath -> IO Handle
#ifdef mingw32_HOST_OS
openWalkedFile path = do
  -- A Windows 'OsPath' is UTF-16, so decoding it is exact.
  shownPath <- decodeFS path
  target <- fileNamespacePath shownPath
  bracketOnError
    (createFile_NoRetry target gENERIC_READ (fILE_SHARE_READ .|. fILE_SHARE_WRITE) Nothing oPEN_EXISTING attributes Nothing)
    closeHandle
    hANDLEToHandle
  where
    -- The native I/O manager adopts only a handle opened for overlapped I/O.
    attributes = case ioSubSystem of
      IoPOSIX -> fILE_ATTRIBUTE_NORMAL
      IoNative -> fILE_ATTRIBUTE_NORMAL .|. fILE_FLAG_OVERLAPPED

-- | The Win32 file-namespace spelling of a path (@\\\\?\\@), which
-- CreateFileW takes past MAX_PATH, as @base@ spells every path it opens.
-- The namespace form is taken literally, so GetFullPathNameW resolves
-- separators, @.@ and @..@ first, as that spelling does in @base@.
fileNamespacePath :: FilePath -> IO FilePath
fileNamespacePath path
  | any (`isPrefixOf` path) namespacePrefixes = pure path
  | otherwise = toNamespace <$> getFullPathName path
  where
    namespacePrefixes = [fileNamespace, "\\\\.\\", "\\??\\"]
    toNamespace full = case full of
      '\\' : '\\' : share -> fileNamespace <> "UNC\\" <> share
      _ -> fileNamespace <> full
    fileNamespace = "\\\\?\\"
#else
openWalkedFile path = do
  pathBytes <- osPathBytes path
  bracketOnError (PosixIO.openFd pathBytes PosixIO.ReadOnly noFollow) PosixIO.closeFd PosixIO.fdToHandle
  where
    noFollow = PosixIO.defaultFileFlags {PosixIO.nofollow = True, PosixIO.nonBlock = True, PosixIO.cloexec = True}
#endif

-- | Run the resolver on a platform-native path.  The resolver contract
-- is 'FilePath', so the path bridges through 'decodeFS', whose contract
-- is the exact round-trip.
resolveExecBit :: ExecBitResolver -> OsPath -> IO Bool
resolveExecBit resolver path = resolver =<< decodeFS path

-- | Read a regular file's contents by platform-native path: the first
-- bytes, as many as the open reports, as upstream's dump reads the size
-- it recorded (@PosixSourceAccessor::readFile@ in
-- posix-source-accessor.cc).  A file that ends before that size is
-- refused, and so is an open that finds no regular file
-- ('openWalkedFile'), as the streaming walk refuses both.
readFileBytes :: OsPath -> IO ByteString
readFileBytes path = do
  shownPath <- decodeFS path
  (size, contents) <-
    accessing WalkReadFile path $
      bracket (openWalkedFile path) hClose $ \handle -> do
        size <- hFileSize handle
        contents <- BS.hGet handle (fromIntegral size)
        pure (size, contents)
  if fromIntegral (BS.length contents) == size
    then pure contents
    else ioError (userError ("serialiseFromPath: " ++ shownPath ++ " shrank while it was read"))

-- | The NAR name for one platform-native path component: on POSIX the
-- raw bytes the filesystem reports, on Windows the UTF-8 encoding of
-- the UTF-16 name - each platform's spelling of the upstream rule that
-- a NAR carries names as byte strings.  Symlink targets take the same
-- path.  The one refusal is a Windows name holding an unpaired
-- surrogate: it has no UTF-8 form and upstream defines no byte
-- spelling for it, so failing loudly beats inventing a name (the same
-- policy 'unsupportedType' applies to a FIFO, a socket or a device).
#ifdef mingw32_HOST_OS
osPathBytes :: OsPath -> IO ByteString
osPathBytes path = case OP.decodeUtf path of
  Just decoded -> pure (TE.encodeUtf8 (T.pack decoded))
  Nothing ->
    fail ("serialiseFromPath: name has no UTF-8 form (unpaired surrogate): " ++ show path)
#else
osPathBytes :: OsPath -> IO ByteString
osPathBytes path = case OP.decodeWith latin1 latin1 path of
  Right decoded -> pure (BS8.pack decoded)
  Left err ->
    -- Unreachable: latin1 decoding is total - byte N reads as code
    -- point N, and Char8 re-truncation above inverts it exactly - but
    -- surfacing the impossible beats hiding it.
    fail ("serialiseFromPath: undecodable name: " ++ show err)
#endif

-- | A symlink target's NAR bytes.  Identical to 'osPathBytes' for a name,
-- except that on Windows the separator is normalised to @\/@: Windows
-- stores a reparse point with backslashes, so a target written @bin\/tool@
-- reads back @bin\\tool@, and a NAR target is the POSIX spelling on every
-- platform so the archive stays host-independent.  A backslash is only
-- ever a separator on Windows, never a filename byte, and it encodes as
-- the single byte @0x5C@ that no multi-byte UTF-8 sequence contains, so
-- the byte-level replacement is exact.  On POSIX a backslash is a
-- legitimate filename byte and is left untouched.
symlinkTargetBytes :: OsPath -> IO ByteString
#ifdef mingw32_HOST_OS
symlinkTargetBytes path = BS.map normalizeSeparator <$> osPathBytes path
  where
    normalizeSeparator b = if b == backslashByte then forwardSlashByte else b
    backslashByte = 0x5C
    forwardSlashByte = 0x2F
#else
symlinkTargetBytes = osPathBytes
#endif

-- ---------------------------------------------------------------------------
-- Streaming filesystem serialisation (IO boundary)
-- ---------------------------------------------------------------------------

-- | Chunk size for streaming file contents: large enough to amortize
-- per-chunk handling in consumers, small enough that one pull's memory
-- and latency stay flat.
narSourceChunkBytes :: Int
narSourceChunkBytes = 131072

-- | One planned piece of the archive: structural bytes rendered up
-- front, or a regular file whose length prefix, contents, and padding
-- stream at pull time.
data NarSegment
  = SegmentBytes !ByteString
  | SegmentFile !OsPath

-- | What the puller is doing between calls.  The 'IORef' holding this
-- is the module's one piece of mutable state - the same deliberate,
-- documented boundary as the streaming write in "NovaCache.Store".
data SourceState
  = SourceSegments ![NarSegment]
  | -- | Mid-file: the open handle, its path for error text, the bytes
    -- still owed, the padding after them, and the remaining segments.
    SourceFile !Handle !OsPath !Word64 !Int ![NarSegment]
  | -- | An exception was raised while a pull ran, and every later pull
    -- rethrows it, so a consumer that catches the failure and pulls
    -- again never reads the empty chunk that marks a clean end.  Held at
    -- 'SomeException', as the codec sources hold theirs: a pull
    -- interrupted after its read consumed bytes it never returned
    -- leaves the archive as torn as one that failed.
    SourceFailed !SomeException
  | SourceDrained

-- | Serialise a filesystem tree as a pull source of NAR chunks,
-- without ever holding a file's contents in memory: the tree's
-- structure is planned up front (names, kinds, symlink targets,
-- executable flags - never contents), so the resolver's IO runs
-- before the first pull; then each pull returns the next chunk, reading
-- regular files 128 KiB at a time.  The empty chunk
-- means end of input and repeats on further pulls - the convention
-- 'NovaCache.Store.writeNarStreaming' consumes, so the two ends
-- compose directly.  Pair with "NovaCache.Hash"'s incremental hashing
-- to compute the NAR hash in the same pass.
--
-- The walk applies the same case-hack resolution and loud failures as
-- 'serialiseFromPathWith', and emits entries in the same bytewise
-- order, so the pulled bytes equal @'serialise' \<tree\>@ exactly.  A
-- file's size is read when its streaming starts and exactly that many
-- bytes are emitted, as upstream's dump does; a file that shrinks
-- mid-stream fails loudly rather than emitting a torn archive.  A
-- failure of an access 'WalkAccess' names throws t'NarWalkError':
-- before the continuation runs for the structure, from the pull for a
-- file's contents.  An exception raised while a pull runs is rethrown
-- by every later pull, so none of them reads as a clean end.  An
-- asynchronous exception can also arrive as a pull returns, after the
-- source has moved past the chunk it was returning, and is not
-- latched, so a consumer must not pull again after an asynchronous
-- exception.  Any file handle still open when the continuation exits
-- is closed.
withNarSource :: CaseHack -> FilePath -> (IO ByteString -> IO a) -> IO a
withNarSource mode = withNarSourceOpts defaultSerialiseOptions {soCaseHack = mode}

-- | 'withNarSource' with every knob explicit.
withNarSourceOpts :: SerialiseOptions -> FilePath -> (IO ByteString -> IO a) -> IO a
withNarSourceOpts opts root consume = do
  rootPath <- encodeFS root
  segments <- planSegments opts rootPath
  stateRef <- newIORef (SourceSegments segments)
  consume (pullChunk stateRef) `finally` (closeHeldFile =<< readIORef stateRef)

-- | Close the file a source state holds open, if it holds one.
closeHeldFile :: SourceState -> IO ()
closeHeldFile state = case state of
  SourceFile handle _ _ _ _ -> hClose handle
  _ -> pure ()

-- | Produce the next chunk of the planned archive, latching any
-- exception raised while the pull runs as 'SourceFailed'.
pullChunk :: IORef SourceState -> IO ByteString
pullChunk stateRef = dispatch =<< readIORef stateRef
  where
    dispatch (SourceSegments segments) = latching (fromSegments segments)
    dispatch (SourceFile handle path owed padLen rest) = latching (inFile handle path owed padLen rest)
    dispatch (SourceFailed failure) = throwIO failure
    dispatch SourceDrained = pure BS.empty

    -- Only the pull itself runs unmasked, so no asynchronous exception
    -- lands between its failure and the latch, or between recording
    -- the failure and closing the file the state held, which once the
    -- state no longer names it only the garbage collector would close.
    -- One delivered as the mask ends after a pull succeeded is not
    -- latched: the state has already moved past the chunk it loses.
    latching pull = mask $ \restore -> either latch pure =<< tryPull (restore pull)

    latch failure = do
      held <- readIORef stateRef
      writeIORef stateRef (SourceFailed failure)
      closeHeldFile held
      throwIO failure

    fromSegments [] = do
      writeIORef stateRef SourceDrained
      pure BS.empty
    fromSegments (SegmentBytes bytes : rest) = do
      writeIORef stateRef (SourceSegments rest)
      pure bytes
    fromSegments (SegmentFile path : rest) = do
      -- The open refuses an entry replaced by a symlink after the plan
      -- read its type, and hFileSize one replaced by a FIFO or a device
      -- ('openWalkedFile'); until the state ref records the handle, the
      -- latch and the continuation's exit cannot see it, so ownership
      -- transfers under bracketOnError.
      accessing WalkReadFile path $
        bracketOnError (openWalkedFile path) hClose $ \handle -> do
          size <- hFileSize handle
          let owed = fromIntegral size :: Word64
          writeIORef stateRef (SourceFile handle path owed (narPadOf owed) rest)
          pure (BL.toStrict (B.toLazyByteString (B.word64LE owed)))

    inFile handle _ 0 padLen rest = do
      hClose handle
      writeIORef stateRef (SourceSegments rest)
      if padLen == 0
        then fromSegments rest
        else pure (BS.replicate padLen 0)
    inFile handle path owed padLen rest = do
      chunk <- accessing WalkReadFile path (BS.hGet handle (fromIntegral (min owed (fromIntegral narSourceChunkBytes))))
      if BS.null chunk
        then do
          shownPath <- decodeFS path
          ioError (userError ("withNarSource: " ++ shownPath ++ " shrank while streaming"))
        else do
          writeIORef
            stateRef
            (SourceFile handle path (owed - fromIntegral (BS.length chunk)) padLen rest)
          pure chunk

-- | 'try' at 'SomeException', monomorphic so the catch-all needs no
-- annotation at the call site.  The caller latches whatever this
-- catches and rethrows it, asynchronous exceptions included.
tryPull :: IO ByteString -> IO (Either SomeException ByteString)
tryPull = try

-- | Plan the archive: every structural byte rendered, file contents
-- deferred as 'SegmentFile's.  Holds structure only - O(entries),
-- never contents.
planSegments :: SerialiseOptions -> OsPath -> IO [NarSegment]
planSegments opts path = do
  pieces <- planNode opts 0 path
  pure (coalesce (PieceBytes (narStr tokMagic) : pieces))

-- | Plan pieces before coalescing: structural builders, or a deferred
-- regular file.
data PlanPiece
  = PieceBytes !B.Builder
  | PieceFile !OsPath

-- | Merge adjacent structural runs and render each strict, so a pull
-- returns a directory's worth of tokens in one chunk instead of one
-- token at a time.
coalesce :: [PlanPiece] -> [NarSegment]
coalesce = go mempty
  where
    go !pending [] = flushOnto pending []
    go !pending (PieceBytes builder : rest) = go (pending <> builder) rest
    go !pending (PieceFile path : rest) =
      flushOnto pending (SegmentFile path : go mempty rest)
    flushOnto pending segments =
      let bytes = BL.toStrict (B.toLazyByteString pending)
       in if BS.null bytes then segments else SegmentBytes bytes : segments

-- | Plan one node at the given depth, mirroring 'walkPath'.
planNode :: SerialiseOptions -> Int -> OsPath -> IO [PlanPiece]
planNode opts depth path
  | depth >= narMaxDepth = tooDeep path
  | otherwise = do
      kind <- entryType path
      case kind of
        RegularEntry -> planRegular (soExecBit opts) path
        DirectoryEntry -> planDirectory opts depth path
        SymlinkEntry -> do
          target <- symlinkTargetBytes =<< accessing WalkReadLink path (getSymbolicLinkTarget path)
          pure [PieceBytes (buildNode (NarSymlink target))]
        UnsupportedEntry -> unsupportedType path

-- | Plan a directory.  Children are ordered by their NAR-name bytes -
-- the same order 'buildNode' emits - not by on-disk order, which can
-- differ on Windows where 'OsPath' sorts by UTF-16 units.
planDirectory :: SerialiseOptions -> Int -> OsPath -> IO [PlanPiece]
planDirectory opts depth path = do
  resolved <- resolvedDirEntries (soCaseHack opts) path
  children <- traverse planChild (sortBy (comparing fst) resolved)
  pure
    ( PieceBytes (narStr tokLParen <> narStr tokType <> narStr tokDirectory)
        : concat children
        ++ [PieceBytes (narStr tokRParen)]
    )
  where
    planChild (entryName, diskName) = do
      node <- planNode opts (depth + 1) (path </> diskName)
      pure
        ( PieceBytes
            ( narStr tokEntry
                <> narStr tokLParen
                <> narStr tokName
                <> narStr entryName
                <> narStr tokNode
            )
            : node
            ++ [PieceBytes (narStr tokRParen)]
        )

-- | Plan a regular file: the node's structure now, its contents at
-- pull time.  The pieces mirror 'buildNode' on 'NarRegular' exactly,
-- with the contents wire string (length, bytes, padding) deferred.
planRegular :: ExecBitResolver -> OsPath -> IO [PlanPiece]
planRegular resolver path = do
  isExec <- resolveExecBit resolver path
  pure
    [ PieceBytes
        ( narStr tokLParen
            <> narStr tokType
            <> narStr tokRegular
            <> execFlag isExec
            <> narStr tokContents
        ),
      PieceFile path,
      PieceBytes (narStr tokRParen)
    ]
