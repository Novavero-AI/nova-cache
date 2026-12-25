{-# LANGUAGE CApiFFI #-}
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
    NarParseError (..),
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
    ExecBitResolver (..),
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
    NarParseError (..),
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
import qualified System.Info
import System.OsPath (OsPath, decodeFS, encodeFS, (</>))
import qualified System.OsPath as OP
#ifdef mingw32_HOST_OS
import Control.Exception (mask_, onException)
import Data.Bits ((.|.))
import Data.List (isPrefixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Error (throwErrnoIfMinus1)
import Foreign.Ptr (ptrToIntPtr)
import GHC.IO.Device (IODeviceType (RegularFile))
import GHC.IO.Handle.FD (fdToHandle')
import GHC.IO.SubSystem (IoSubSystem (..), ioSubSystem)
import System.Directory.OsPath (doesDirectoryExist, executable, getPermissions, getSymbolicLinkTarget, listDirectory, pathIsSymbolicLink)
import System.IO (Handle, IOMode (ReadMode), hClose, hFileSize)
import System.IO.Error (annotateIOError, ioeSetFileName)
import System.Posix.Internals (c_close, o_BINARY, o_RDONLY)
import System.Win32.File (closeHandle, createFile_NoRetry, fILE_ATTRIBUTE_NORMAL, fILE_FLAG_OVERLAPPED, fILE_SHARE_READ, fILE_SHARE_WRITE, gENERIC_READ, oPEN_EXISTING)
import System.Win32.Info (getFullPathName)
import System.Win32.Types (HANDLE, hANDLEToHandle, _open_osfhandle)
#else
import Control.Monad (when)
import qualified Data.ByteString.Char8 as BS8
import Foreign.C.Error (throwErrnoIfMinus1)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import System.IO (Handle, hClose, hFileSize, latin1)
import System.IO.Error (annotateIOError, ioeSetFileName)
import System.Posix.ByteString.FilePath (throwErrnoPathIfMinus1, throwErrnoPathIfMinus1Retry_, withFilePath)
import qualified System.Posix.Directory.ByteString as PosixDir
import System.Posix.Directory.Fd (unsafeOpenDirStreamFd)
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO.ByteString as PosixIO
import System.Posix.Types (CMode (..), CSsize (..), DeviceID, Fd (..), FileID, FileMode)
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
-- limits included, and refuses the rest with the 'NarParseError' that
-- parser fails with.  Contents events are slices of the input, so
-- single-chunk files rebuild by sharing, not copying.
deserialise :: ByteString -> Either NarParseError NarEntry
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
applyEvent :: NarEvent -> [BuildFrame] -> Maybe NarEntry -> Either NarParseError ([BuildFrame], Maybe NarEntry)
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

malformedEventStream :: NarParseError
malformedEventStream = NarMalformed "malformed NAR event stream"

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
  = -- | Reading the entry's own status, without following a symlink,
    -- for its type, and under 'ExecBitFromMode' on POSIX for a regular
    -- file's executable bit.  On POSIX this is @fstatat@ with
    -- @AT_SYMLINK_NOFOLLOW@: of the root by its path, as @lstat@ reads
    -- it, and of an entry below the root by its name beneath its
    -- directory's descriptor.
    WalkStatus
  | -- | Reading a symlink's target.  On POSIX this is @readlinkat@: of
    -- the root by its path, as @readlink@ reads it, and of an entry
    -- below the root by its name beneath its directory's descriptor.
    WalkReadLink
  | -- | Opening a directory and listing its entries.
    WalkListDirectory
  | -- | Opening a regular file and reading its size and contents.  On
    -- POSIX a pull of 'withNarSource' opens the directories between the
    -- root and the file again to reach it, so a failure to open one of
    -- them, or one that is not the directory the plan listed, is this
    -- failure of the file.
    WalkReadFile
  deriving (Eq, Show)

-- | A filesystem access that failed while a tree was walked for
-- serialisation: which access, on which entry, and the 'IOException'
-- it raised, so a caller can tell an unreadable file from an
-- unlistable directory without parsing GHC's text.
--
-- Refusals the walk raises itself rather than an access raising them
-- (an entry of a type a NAR cannot hold, a case-hack name collision, a
-- file that ends before the size its open reported) stay 'IOException's,
-- but for a pull's refusal of a directory that is not the one the plan
-- listed, which fails the open of the file beneath it, as a
-- 'WalkReadFile' failure of the file ('withNarSource').  A
-- function of the path ('ExecBitFromPath') runs outside these accesses,
-- since a caller's function may throw anything, so what it throws
-- arrives as thrown, as does what 'ExecBitFromMode' raises on Windows,
-- where it reads the file's permissions by its path.  On POSIX
-- 'ExecBitFromMode' reads nothing beyond the entry's status.
data NarWalkError = NarWalkError
  { -- | The access that failed.
    nweAccess :: !WalkAccess,
    -- | The entry it failed on: the root as given, extended by the
    -- on-disk name of each entry below it (under 'CaseHackEnabled',
    -- the suffixed spelling the walk was reading).  The same
    -- 'decodeFS' rendering an 'ExecBitResolver' receives, so
    -- 'encodeFS' recovers its exact bytes.
    nwePath :: !FilePath,
    -- | What the access raised, with 'nwePath' as its file name: an
    -- access beneath a directory's descriptor knows the entry only by
    -- its name there.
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
-- it throws as a t'NarWalkError', named by the entry's path.  Nothing
-- else is caught, so an asynchronous exception passes through as
-- itself.
accessing :: WalkAccess -> OsPath -> IO a -> IO a
accessing access path action = action `catch` failed
  where
    failed :: IOException -> IO b
    failed cause = do
      shownPath <- decodeFS path
      throwIO (NarWalkError access shownPath (ioeSetFileName cause shownPath))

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

-- | Where a walk takes a regular file's executable flag from.  The
-- answer lands verbatim in the entry's (or stream's) executable flag.
data ExecBitResolver
  = -- | The owner-execute bit of the mode the walk read for the file's
    -- type, as upstream's dump reads it (@st_mode & S_IXUSR@ of the
    -- status that classifies the entry), so no read is made for it.  On
    -- POSIX that status is read beneath the descriptor of the directory
    -- that lists the file, so the bit is the listed file's own even
    -- after a directory on its way was replaced by a symlink.  Not
    -- 'System.Directory.OsPath.getPermissions', which answers from
    -- @access(2)@ - what the CALLING PROCESS may do - and so diverges
    -- for root (any execute bit reads as executable), ACLs, and files
    -- the caller does not own; the flag lands in NAR bytes, so that
    -- divergence moves a hash.
    --
    -- Windows has no mode bit, so there the answer is
    -- 'System.Directory.OsPath.getPermissions' of the file, which
    -- answers from its extension.
    ExecBitFromMode
  | -- | A function of the file's platform-native ON-DISK path - under
    -- 'CaseHackEnabled' that is the suffixed spelling the walk is
    -- reading, not the stripped NAR entry name.  Lets a store that
    -- models the bit outside POSIX permissions (an NTFS alternate data
    -- stream, a sidecar, a database) serialise correct NAR bytes in the
    -- same walk, streaming included.
    --
    -- The path is the walk's own 'decodeFS' rendering: pass it to any
    -- 'FilePath'-taking API as-is; 'encodeFS' it first to compare raw
    -- bytes, since a non-UTF-8 name arrives with surrogate escapes.  A
    -- read by the path resolves every directory on the way again, so it
    -- follows a directory replaced by a symlink after the walk listed
    -- it, which the walk itself does not.
    ExecBitFromPath !(FilePath -> IO Bool)

-- | The stock resolver: 'ExecBitFromMode'.
defaultExecBitResolver :: ExecBitResolver
defaultExecBitResolver = ExecBitFromMode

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
--
-- On POSIX the walk reads everything below the root beneath the
-- descriptor of the directory that lists it, as upstream's dump does, so
-- nothing below the root is reached through a symlink: a directory
-- replaced by a symlink mid-walk is not followed.  The walk
-- goes on reading the directory it opened, as upstream's does, or
-- refuses the symlink at the open that meets it.  Under
-- 'ExecBitFromMode', the default, a file's executable bit comes from
-- the status read that classifies it, so it is the bit of the file the
-- walk archives.  It holds one
-- descriptor for each directory between the root and the entry it is
-- reading, at most 'narMaxDepth' of them, and closes them all however
-- it ends.  The root is opened by its path: a symlink among its
-- ancestors is followed, and a root that is itself a symlink is
-- archived as one.
serialiseFromPath :: FilePath -> IO NarEntry
serialiseFromPath = serialiseFromPathOpts defaultSerialiseOptions

-- | 'serialiseFromPath' with the case-hack mode explicit, for callers
-- and tests that need behavior independent of the host platform.
serialiseFromPathWith :: CaseHack -> FilePath -> IO NarEntry
serialiseFromPathWith mode = serialiseFromPathOpts defaultSerialiseOptions {soCaseHack = mode}

-- | 'serialiseFromPath' with every knob explicit.
serialiseFromPathOpts :: SerialiseOptions -> FilePath -> IO NarEntry
serialiseFromPathOpts opts path = do
  rootPath <- encodeFS path
  withRoot rootPath (walkNode opts 0)

-- | Walk one entry at the given depth below the root.  Child names
-- reach the archive byte-true ('listEntries'); only the root enters as
-- 'FilePath', and the root's own name never appears in a NAR.
walkNode :: SerialiseOptions -> Int -> WalkEntry -> IO NarEntry
walkNode opts depth entry
  | depth >= narMaxDepth = tooDeep (entryPath entry)
  | otherwise = do
      kind <- entryType entry
      case kind of
        RegularEntry mode -> buildRegularFile (soExecBit opts) entry mode
        DirectoryEntry -> buildDirectory opts depth entry
        SymlinkEntry -> NarSymlink <$> linkTarget entry
        UnsupportedEntry -> unsupportedType (entryPath entry)

-- | An entry's type as the walk reads it: one of the three a NAR holds,
-- or any other (a FIFO, a socket, a device).
data EntryType
  = -- | A regular file, with what the walk read of its mode.
    RegularEntry !EntryMode
  | DirectoryEntry
  | SymlinkEntry
  | UnsupportedEntry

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
buildDirectory :: SerialiseOptions -> Int -> WalkEntry -> IO NarEntry
buildDirectory opts depth dir = do
  resolved <- resolvedDirEntries (soCaseHack opts) dir
  NarDirectory <$> traverse walkChild resolved
  where
    walkChild (entryName, child) = do
      node <- walkNode opts (depth + 1) child
      pure (entryName, node)

-- | A directory's children as (NAR name, entry) pairs under the
-- case-hack mode.  Under 'CaseHackEnabled', each on-disk name is
-- stripped of the case-hack suffix and entries are ordered by the
-- STRIPPED name (the NAR name); two on-disk names stripping to the
-- same entry name fail loudly, as upstream's serialiser does -
-- continuing would emit an archive with duplicate entries no parser
-- accepts.
resolvedDirEntries :: CaseHack -> WalkEntry -> IO [(ByteString, WalkEntry)]
resolvedDirEntries mode dir = do
  named <- listEntries dir
  case unhackedDirNames mode named of
    Left (collidedA, collidedB) -> do
      pathA <- decodeFS (entryPath collidedA)
      pathB <- decodeFS (entryPath collidedB)
      fail
        ( "serialiseFromPath: file name collision between '"
            ++ pathA
            ++ "' and '"
            ++ pathB
            ++ "' after case-hack stripping"
        )
    Right resolved -> pure resolved

-- | Resolve (NAR name, entry) pairs for a directory's children, given
-- each under its on-disk name.  Under 'CaseHackDisabled' pairs pass
-- through verbatim (serialisation sorts at emit).  Under
-- 'CaseHackEnabled' the case-hack suffix is stripped from each NAR name
-- and pairs are re-sorted by the stripped bytes; @Left@ carries the
-- first pair of entries whose stripped names coincide.
unhackedDirNames :: CaseHack -> [(ByteString, entry)] -> Either (entry, entry) [(ByteString, entry)]
unhackedDirNames CaseHackDisabled named = Right named
unhackedDirNames CaseHackEnabled named =
  detectCollision (sortBy (comparing fst) (map resolve named))
  where
    resolve (nameBytes, entry) =
      let (unhacked, rest) = BS.breakSubstring caseHackSuffix nameBytes
       in if BS.null rest
            then (nameBytes, entry)
            else (unhacked, entry)
    detectCollision resolved =
      case [ (entryA, entryB)
           | ((nameA, entryA), (nameB, entryB)) <- zip resolved (drop 1 resolved),
             nameA == nameB
           ] of
        (collided : _) -> Left collided
        [] -> Right resolved

-- | Build a regular file entry, given what the walk read of its mode.
-- The executable bit is resolved before the contents are read, as the
-- streaming walk's plan resolves it.
buildRegularFile :: ExecBitResolver -> WalkEntry -> EntryMode -> IO NarEntry
buildRegularFile resolver entry mode = do
  isExec <- resolveExecBit resolver entry mode
  contents <- readFileBytes entry
  pure (NarRegular isExec contents)

-- | A regular file's executable flag under a resolver, given what the
-- walk read of its mode.  A function of the path is given the
-- platform-native path through 'decodeFS', whose contract is the exact
-- round-trip.
resolveExecBit :: ExecBitResolver -> WalkEntry -> EntryMode -> IO Bool
resolveExecBit resolver entry mode = case resolver of
  ExecBitFromMode -> modeExecBit entry mode
  ExecBitFromPath ofPath -> ofPath =<< decodeFS (entryPath entry)

-- | Read a regular file's contents: the first bytes, as many as the
-- open reports, as upstream's dump reads the size it recorded.  A file
-- that ends before that size is refused, and so is an
-- open that finds no regular file ('openWalkedFile'), as the streaming
-- walk refuses both.
readFileBytes :: WalkEntry -> IO ByteString
readFileBytes entry = do
  shownPath <- decodeFS path
  (size, contents) <-
    accessing WalkReadFile path $
      bracket (openWalkedFile entry) hClose $ \handle -> do
        size <- hFileSize handle
        contents <- BS.hGet handle (fromIntegral size)
        pure (size, contents)
  if fromIntegral (BS.length contents) == size
    then pure contents
    else ioError (userError ("serialiseFromPath: " ++ shownPath ++ " shrank while it was read"))
  where
    path = entryPath entry

-- ---------------------------------------------------------------------------
-- Reaching a tree's entries (platform boundary)
-- ---------------------------------------------------------------------------

-- | An entry of the tree being walked, as the walk reaches it.
--
-- On POSIX an entry below the root is read by its name beneath the
-- descriptor of the directory that lists it, as upstream's dump reads
-- one, so no component after the root is reached through a symlink.  A
-- directory replaced while the walk holds it open is still
-- the directory the walk reads, one replaced by a symlink before the
-- walk opens it is refused by that open, and one the walk opens again
-- after it listed it must be the directory it listed ('directoryFd').
-- The root is reached by its path as given, without following a
-- symlink in its own place: upstream follows the symlinks among a
-- root's ancestors and no other (@makeFSSourceAccessor@ there).
--
-- On Windows every entry is reached by its path.
#ifdef mingw32_HOST_OS
newtype WalkEntry = WalkEntry
  { -- | The root as given, extended by the on-disk name of each entry
    -- below it: what a resolver and a failure name.
    entryPath :: OsPath
  }
#else
data WalkEntry = WalkEntry
  { -- | The root as given, extended by the on-disk name of each entry
    -- below it: what a resolver and a failure name.
    entryPath :: !OsPath,
    -- | The directory that lists the entry and the entry's name there,
    -- or 'Nothing' for the root.
    entryWithin :: !(Maybe (WalkEntry, ByteString)),
    -- | Which directory the walk listed, on the directory its entries
    -- name in 'entryWithin'; 'Nothing' on any other entry.
    entryListed :: !(Maybe DirectoryId),
    -- | The directories the walk holds open, by path, innermost first
    -- ('directoryFd').
    entryHeld :: !(IORef [(OsPath, Fd)])
  }
#endif

-- | Run a walk on its root, closing every directory the walk holds
-- open however it ends.
withRoot :: OsPath -> (WalkEntry -> IO a) -> IO a
#ifdef mingw32_HOST_OS
withRoot path use = use (WalkEntry path)
#else
withRoot path use = bracket (newIORef []) (closeHeldDownTo 0) (use . WalkEntry path Nothing Nothing)
#endif

-- | Close every directory a walk holds open below its root, so that
-- what the walk reads next it reaches from the root's descriptor.
closeBelowRoot :: WalkEntry -> IO ()
#ifdef mingw32_HOST_OS
closeBelowRoot _ = pure ()
#else
closeBelowRoot root = closeHeldDownTo 1 (entryHeld root)
#endif

-- | What the walk reads of a regular file's mode with its type: on POSIX
-- the mode itself, from the status read that classifies the file, and
-- on Windows, which has no mode, nothing.
#ifdef mingw32_HOST_OS
type EntryMode = ()
#else
type EntryMode = FileMode
#endif

-- | The executable flag 'ExecBitFromMode' answers for a regular file:
-- on POSIX the owner-execute bit of the mode the walk read, and on
-- Windows 'System.Directory.OsPath.getPermissions' of the file, which
-- answers from its extension.
modeExecBit :: WalkEntry -> EntryMode -> IO Bool
#ifdef mingw32_HOST_OS
modeExecBit (WalkEntry path) () = executable <$> getPermissions path
#else
modeExecBit _ mode = pure (Posix.intersectFileModes mode Posix.ownerExecuteMode /= Posix.nullFileMode)
#endif

-- | Read an entry's type without following a symlink in its place.  On
-- POSIX this is one @fstatat@ with @AT_SYMLINK_NOFOLLOW@, classified by
-- its file mode as upstream's dump classifies it: @S_ISREG@, @S_ISDIR@,
-- @S_ISLNK@, and any other type unsupported.
entryType :: WalkEntry -> IO EntryType
#ifdef mingw32_HOST_OS
-- Windows has no file mode.  The directory package reads any reparse
-- point as a link and anything that is neither a link nor a directory
-- as a file, so no entry reads as unsupported here; a reparse point
-- that is not a symlink or a junction fails its target read instead.
entryType (WalkEntry path) = accessing WalkStatus path $ do
  isSym <- pathIsSymbolicLink path
  if isSym
    then pure SymlinkEntry
    else do
      isDir <- doesDirectoryExist path
      pure (if isDir then DirectoryEntry else RegularEntry ())
#else
entryType entry = typeOf <$> accessing WalkStatus (entryPath entry) (reaching entry modeAt)
  where
    typeOf mode
      | fileType == Posix.regularFileMode = RegularEntry mode
      | fileType == Posix.directoryMode = DirectoryEntry
      | fileType == Posix.symbolicLinkMode = SymlinkEntry
      | otherwise = UnsupportedEntry
      where
        fileType = Posix.intersectFileModes mode Posix.fileTypeModes
#endif

-- | A symlink's target as NAR bytes: on POSIX the raw bytes the link
-- holds, on Windows 'osPathBytes' of the target with the separator
-- normalised to @\/@.  Windows stores a reparse point with backslashes,
-- so a target written @bin\/tool@ reads back @bin\\tool@, and a NAR
-- target is the POSIX spelling on every platform so the archive stays
-- host-independent.  A backslash is only ever a separator on Windows,
-- never a filename byte, and it encodes as the single byte @0x5C@ that
-- no multi-byte UTF-8 sequence contains, so the byte-level replacement
-- is exact.  On POSIX a backslash is a legitimate filename byte and is
-- left untouched.
linkTarget :: WalkEntry -> IO ByteString
#ifdef mingw32_HOST_OS
linkTarget (WalkEntry path) = do
  target <- accessing WalkReadLink path (getSymbolicLinkTarget path)
  BS.map normalizeSeparator <$> osPathBytes target
  where
    normalizeSeparator b = if b == backslashByte then forwardSlashByte else b
    backslashByte = 0x5C
    forwardSlashByte = 0x2F
#else
linkTarget entry = accessing WalkReadLink (entryPath entry) (reaching entry readLinkAt)
#endif

-- | A directory's children, each under the NAR bytes of its on-disk
-- name ('osPathBytes'), in the order of the platform's own names: on
-- POSIX the raw bytes, on Windows the UTF-16 units.  On POSIX the names
-- are read through the directory's descriptor, the one its children are
-- then read beneath, so the listing and those reads are of one
-- directory, and each child carries which directory that was, so that
-- the walk can tell whether a directory it opens again is the one it
-- listed.
listEntries :: WalkEntry -> IO [(ByteString, WalkEntry)]
#ifdef mingw32_HOST_OS
listEntries (WalkEntry path) = do
  names <- sort <$> accessing WalkListDirectory path (listDirectory path)
  traverse child names
  where
    child diskName = do
      nameBytes <- osPathBytes diskName
      pure (nameBytes, WalkEntry (path </> diskName))
#else
listEntries dir = do
  (listed, names) <- accessing WalkListDirectory path $ do
    fd <- directoryFd dir
    (,) <$> directoryId fd <*> directoryNames fd
  traverse (child dir {entryListed = Just listed}) (sort names)
  where
    path = entryPath dir
    child parent name = do
      diskName <- osPathOfBytes name
      pure (name, dir {entryPath = path </> diskName, entryWithin = Just (parent, name), entryListed = Nothing})
#endif

-- | Open a regular file the walk classified, for reading.  On POSIX the
-- open is beneath the descriptor of the directory that lists the file
-- and does not follow a symlink in the file's own place, as upstream's
-- dump's does not, so an entry replaced by a symlink
-- after its status was read is refused here, and one replaced by another
-- type that is not a regular file is refused by the size read after it,
-- which 'hFileSize' refuses on such a handle.  The open does not block,
-- so a FIFO swapped in does not wait for a writer.  On Windows the file
-- is opened as named, through CreateFileW with the access, sharing and
-- path spelling @base@'s open uses for a read, so a refusal keeps
-- Windows' own reason: @base@ reports every error but the few it maps as
-- @EINVAL@, a file antivirus software blocks among them.
openWalkedFile :: WalkEntry -> IO Handle
#ifdef mingw32_HOST_OS
openWalkedFile (WalkEntry path) = do
  -- A Windows 'OsPath' is UTF-16, so decoding it is exact.
  shownPath <- decodeFS path
  target <- fileNamespacePath shownPath
  -- Interrupts are masked until the file has one owner that closes it.
  mask_ $
    createFile_NoRetry target gENERIC_READ (fILE_SHARE_READ .|. fILE_SHARE_WRITE) Nothing oPEN_EXISTING attributes Nothing
      >>= readingHandle shownPath
  where
    -- The native I/O manager adopts only a handle opened for overlapped I/O.
    attributes = case ioSubSystem of
      IoPOSIX -> fILE_ATTRIBUTE_NORMAL
      IoNative -> fILE_ATTRIBUTE_NORMAL .|. fILE_FLAG_OVERLAPPED

-- | A file opened for reading as a 'Handle', which owns it from then on; a
-- failure closes it.  GHC lets a process hold a file open for writing once
-- and with no reader beside it, and takes a descriptor it adopts on Windows
-- for one that writes, since it cannot ask which it is.  So the descriptor
-- is adopted as a reader's, and two walks in one process can read a file at
-- the same time.
readingHandle :: FilePath -> HANDLE -> IO Handle
readingHandle path file = case ioSubSystem of
  IoNative -> hANDLEToHandle file `onException` closeHandle file
  IoPOSIX -> do
    fd <-
      throwErrnoIfMinus1 "_open_osfhandle" (_open_osfhandle (fromIntegral (ptrToIntPtr file)) (o_RDONLY .|. o_BINARY))
        `onException` closeHandle file
    fdToHandle' fd (Just RegularFile) False path ReadMode True `onException` c_close fd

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
openWalkedFile entry =
  reaching entry $ \dir name ->
    bracketOnError (PosixIO.openFdAt dir name PosixIO.ReadOnly noFollow) PosixIO.closeFd PosixIO.fdToHandle
  where
    noFollow = PosixIO.defaultFileFlags {PosixIO.nofollow = True, PosixIO.nonBlock = True, PosixIO.cloexec = True}
#endif

-- | The NAR name for one platform-native path component: on POSIX the
-- raw bytes the filesystem reports, on Windows the UTF-8 encoding of
-- the UTF-16 name - each platform's spelling of the upstream rule that
-- a NAR carries names as byte strings.  The one refusal is a Windows
-- name holding an unpaired surrogate: it has no UTF-8 form and upstream
-- defines no byte spelling for it, so failing loudly beats inventing a
-- name (the same policy 'unsupportedType' applies to a FIFO, a socket
-- or a device).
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

#ifndef mingw32_HOST_OS

-- | The path component a name's raw bytes spell: the inverse of
-- 'osPathBytes'.
osPathOfBytes :: ByteString -> IO OsPath
osPathOfBytes bytes = case OP.encodeWith latin1 latin1 (BS8.unpack bytes) of
  Right path -> pure path
  Left err ->
    -- Unreachable: Char8 unpacking yields code points below 256, each
    -- of which latin1 encodes as the byte it came from.
    fail ("serialiseFromPath: unencodable name: " ++ show err)

-- | Run a call on an entry where POSIX reaches it: its name beneath the
-- descriptor of the directory that lists it, or for the root its path
-- as given, which the call resolves as any path is resolved.
reaching :: WalkEntry -> (Maybe Fd -> ByteString -> IO a) -> IO a
reaching entry call = case entryWithin entry of
  Nothing -> call Nothing =<< osPathBytes (entryPath entry)
  Just (dir, name) -> do
    fd <- directoryFd dir
    call (Just fd) name

-- | The descriptor of a directory of the tree, which the walk opens
-- beneath its parent's without following a symlink in its place
-- (@O_NOFOLLOW | O_DIRECTORY@, as upstream opens each component) and holds
-- open while it reads beneath it.
--
-- A walk reads a tree depth first, so a directory it reads next is
-- either one it holds open or one beneath such a directory, and every
-- directory it holds that is not an ancestor of what it reads is one it
-- has finished: those are closed here.  The walk therefore holds one
-- descriptor for each directory between the root and the entry it is
-- reading, as upstream's dump holds one for each level of its recursion,
-- which 'narMaxDepth' bounds.
--
-- A directory the walk has listed and no longer holds, as a pull of
-- 'withNarSource' reaches one, is opened by its name again and refused
-- unless it has the device and inode of the directory the walk listed,
-- whatever stands in its place, so that what the walk reads beneath it
-- is what it listed.
directoryFd :: WalkEntry -> IO Fd
directoryFd dir = do
  open <- readIORef held
  case break ((== entryPath dir) . fst) open of
    ([], (_, fd) : _) -> pure fd
    (_, kept@((_, fd) : _)) -> fd <$ closeHeldDownTo (length kept) held
    (_, []) ->
      -- Masked from the open on, so no asynchronous exception lands
      -- between the open and either the record of the descriptor, which
      -- is what closes it, or its close when the check refuses it: the
      -- walk records only a directory it has checked.
      reaching dir $ \parent name -> mask $ \_ ->
        bracketOnError (PosixIO.openFdAt parent name PosixIO.ReadOnly noFollowDirectory) PosixIO.closeFd $ \fd -> do
          case entryListed dir of
            Nothing -> pure ()
            Just listed -> do
              found <- directoryId fd
              when (found /= listed) (notListed dir)
          outer <- readIORef held
          fd <$ writeIORef held ((entryPath dir, fd) : outer)
  where
    held = entryHeld dir
    noFollowDirectory = PosixIO.defaultFileFlags {PosixIO.nofollow = True, PosixIO.directory = True, PosixIO.cloexec = True}

-- | Close the directories a walk holds open, innermost first, until it
-- holds no more than the number given.  Each descriptor leaves the
-- record before its close runs, so one whose close fails is not closed
-- twice, and the rest are still closed.
closeHeldDownTo :: Int -> IORef [(OsPath, Fd)] -> IO ()
closeHeldDownTo keep held = do
  open <- readIORef held
  case open of
    (_, fd) : outer
      | length open > keep ->
          mask (\_ -> writeIORef held outer >> PosixIO.closeFd fd) `finally` closeHeldDownTo keep held
    _ -> pure ()

-- | Which directory a descriptor is open on: its device and inode
-- (@st_dev@ and @st_ino@).
data DirectoryId = DirectoryId !DeviceID !FileID
  deriving (Eq)

-- | Which directory a descriptor is open on, by @fstat@.
directoryId :: Fd -> IO DirectoryId
directoryId fd = do
  status <- Posix.getFdStatus fd
  pure (DirectoryId (Posix.deviceID status) (Posix.fileID status))

-- | Refuse a directory a pull of 'withNarSource' opened by its name
-- again and found to be another than the one the plan listed, the
-- only walk that opens a listed directory again.
notListed :: WalkEntry -> IO a
notListed dir = do
  shownPath <- decodeFS (entryPath dir)
  ioError (userError ("withNarSource: directory '" ++ shownPath ++ "' is not the one the plan listed"))

-- | The names a directory holds, but for @.@ and @..@, read through a
-- duplicate of its descriptor: the stream @fdopendir@ makes owns the
-- descriptor it is given and closes it, as 'unsafeOpenDirStreamFd' does
-- when it can make none, and the walk keeps the directory's own to read
-- its children beneath.  The duplicate shares the directory's read
-- position, which nothing else reads: the walk lists a directory once.
directoryNames :: Fd -> IO [ByteString]
directoryNames fd = bracket (unsafeOpenDirStreamFd =<< duplicate fd) PosixDir.closeDirStream (collect [])
  where
    collect names stream = do
      next <- PosixDir.readDirStreamMaybe stream
      case next of
        Nothing -> pure names
        Just name
          | name == "." || name == ".." -> collect names stream
          | otherwise -> collect (name : names) stream

-- | A duplicate of a descriptor that a child process does not inherit,
-- as it inherits none of the walk's own: @fcntl@ with
-- @F_DUPFD_CLOEXEC@, where @dup@ makes a duplicate that an exec keeps
-- open.
duplicate :: Fd -> IO Fd
duplicate (Fd fd) = Fd <$> throwErrnoIfMinus1 "fcntl" (c_fcntl_dupfd fd dupFdCloexec lowestDescriptor)
  where
    lowestDescriptor = 0

-- | An entry's file mode, read without following a symlink in the
-- entry's own place: @fstatat@ with @AT_SYMLINK_NOFOLLOW@, through the
-- shim in cbits, since the unix package binds no @fstatat@.
modeAt :: Maybe Fd -> ByteString -> IO FileMode
modeAt dir name =
  withFilePath name $ \namePtr ->
    alloca $ \modePtr -> do
      throwErrnoPathIfMinus1Retry_ "fstatat" name (c_nova_nar_mode_at (atDescriptor dir) namePtr modePtr)
      peek modePtr

-- | A symlink's target: @readlinkat@ into a buffer that grows until the
-- target leaves room in it, since one that fills the buffer may have
-- been cut short.
readLinkAt :: Maybe Fd -> ByteString -> IO ByteString
readLinkAt dir name = withFilePath name (readInto initialLinkTargetBytes)
  where
    readInto size namePtr = do
      target <- allocaBytes size $ \buffer -> do
        len <- fromIntegral <$> throwErrnoPathIfMinus1 "readlinkat" name (c_readlinkat (atDescriptor dir) namePtr buffer (fromIntegral size))
        if len < size
          then Just <$> BS.packCStringLen (buffer, len)
          else pure Nothing
      maybe (readInto (2 * size) namePtr) pure target

-- | The first buffer a symlink's target is read into: upstream's own
-- first size on Linux (@PATH_MAX \/ 4@), which holds nearly every
-- target in one read.
initialLinkTargetBytes :: Int
initialLinkTargetBytes = 1024

-- | The descriptor argument of an @*at@ call: the directory's, or
-- @AT_FDCWD@ for a path resolved as any path is.
atDescriptor :: Maybe Fd -> CInt
atDescriptor = maybe atFdCwd (\(Fd fd) -> fd)

foreign import capi unsafe "nova_nar.h nova_nar_mode_at"
  c_nova_nar_mode_at :: CInt -> CString -> Ptr CMode -> IO CInt

foreign import capi unsafe "unistd.h readlinkat"
  c_readlinkat :: CInt -> CString -> CString -> CSize -> IO CSsize

foreign import capi unsafe "fcntl.h fcntl"
  c_fcntl_dupfd :: CInt -> CInt -> CInt -> IO CInt

foreign import capi "fcntl.h value AT_FDCWD"
  atFdCwd :: CInt

foreign import capi "fcntl.h value F_DUPFD_CLOEXEC"
  dupFdCloexec :: CInt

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
  | SegmentFile !WalkEntry

-- | What the puller is doing between calls.  The 'IORef' holding this,
-- and on POSIX the record of the directories a walk holds open, which
-- each t'WalkEntry' shares, are the module's mutable state - the same
-- deliberate, documented boundary as the streaming write in
-- "NovaCache.Store".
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
-- is closed.  The pull is valid only inside the continuation: one made
-- after it returns opens what it reads anew, on POSIX the root
-- included, and nothing closes what that pull opens.
--
-- On POSIX the plan reads the tree beneath its directories'
-- descriptors, as 'serialiseFromPath' does, and then keeps only the
-- root directory's, open until the continuation exits, since a plan may
-- list more directories than a process may hold open.  A pull that
-- opens a file reaches it from that descriptor, opening each directory
-- on the way that an earlier pull did not leave open beneath the one
-- before it, without following a symlink.  A pull holds one descriptor
-- for each directory between the root and the file it is reading, at
-- most 'narMaxDepth' of them, and every one still open when the
-- continuation exits is closed.
--
-- So no pull follows a symlink, but a pull reaches a directory the plan
-- listed by its name again, where upstream's dump holds a
-- directory open while it reads the directory's entries, as
-- 'serialiseFromPath' does.  A pull refuses a directory it opens again
-- unless it has the device and inode of the one the plan listed, so it
-- reads beneath no other.  This is the one place the walk differs from
-- upstream's dump: a directory moved aside after the plan listed it and
-- before a pull opens it again is refused by that pull, as a
-- 'WalkReadFile' failure of the file, whatever stands in its place, a
-- symlink, another directory or nothing, where upstream archives the
-- file in the directory it listed.  A directory removed is refused by
-- both, though a pull takes a directory made in its place for the one
-- the plan listed when the filesystem gives it the inode the removal
-- freed.  Holding every directory the plan listed open until its last
-- file is pulled could take more descriptors than a process may hold,
-- and reading the structure in the pulls instead would move its
-- failures and the resolver's IO from before the continuation into the
-- pulls.
withNarSource :: CaseHack -> FilePath -> (IO ByteString -> IO a) -> IO a
withNarSource mode = withNarSourceOpts defaultSerialiseOptions {soCaseHack = mode}

-- | 'withNarSource' with every knob explicit.
withNarSourceOpts :: SerialiseOptions -> FilePath -> (IO ByteString -> IO a) -> IO a
withNarSourceOpts opts root consume = do
  rootPath <- encodeFS root
  withRoot rootPath $ \rootEntry -> do
    segments <- planSegments opts rootEntry
    closeBelowRoot rootEntry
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
    fromSegments (SegmentFile entry : rest) = do
      -- The open refuses an entry replaced by a symlink after the plan
      -- read its type, and on POSIX one whose directory was, and
      -- hFileSize one replaced by a FIFO or a device ('openWalkedFile');
      -- until the state ref records the handle, the latch and the
      -- continuation's exit cannot see it, so ownership transfers under
      -- bracketOnError.
      let path = entryPath entry
      accessing WalkReadFile path $
        bracketOnError (openWalkedFile entry) hClose $ \handle -> do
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
planSegments :: SerialiseOptions -> WalkEntry -> IO [NarSegment]
planSegments opts root = do
  pieces <- planNode opts 0 root
  pure (coalesce (PieceBytes (narStr tokMagic) : pieces))

-- | Plan pieces before coalescing: structural builders, or a deferred
-- regular file.
data PlanPiece
  = PieceBytes !B.Builder
  | PieceFile !WalkEntry

-- | Merge adjacent structural runs and render each strict, so a pull
-- returns a directory's worth of tokens in one chunk instead of one
-- token at a time.
coalesce :: [PlanPiece] -> [NarSegment]
coalesce = go mempty
  where
    go !pending [] = flushOnto pending []
    go !pending (PieceBytes builder : rest) = go (pending <> builder) rest
    go !pending (PieceFile entry : rest) =
      flushOnto pending (SegmentFile entry : go mempty rest)
    flushOnto pending segments =
      let bytes = BL.toStrict (B.toLazyByteString pending)
       in if BS.null bytes then segments else SegmentBytes bytes : segments

-- | Plan one node at the given depth, mirroring 'walkNode'.
planNode :: SerialiseOptions -> Int -> WalkEntry -> IO [PlanPiece]
planNode opts depth entry
  | depth >= narMaxDepth = tooDeep (entryPath entry)
  | otherwise = do
      kind <- entryType entry
      case kind of
        RegularEntry mode -> planRegular (soExecBit opts) entry mode
        DirectoryEntry -> planDirectory opts depth entry
        SymlinkEntry -> do
          target <- linkTarget entry
          pure [PieceBytes (buildNode (NarSymlink target))]
        UnsupportedEntry -> unsupportedType (entryPath entry)

-- | Plan a directory.  Children are ordered by their NAR-name bytes -
-- the same order 'buildNode' emits - not by on-disk order, which can
-- differ on Windows where 'OsPath' sorts by UTF-16 units.
planDirectory :: SerialiseOptions -> Int -> WalkEntry -> IO [PlanPiece]
planDirectory opts depth dir = do
  resolved <- resolvedDirEntries (soCaseHack opts) dir
  children <- traverse planChild (sortBy (comparing fst) resolved)
  pure
    ( PieceBytes (narStr tokLParen <> narStr tokType <> narStr tokDirectory)
        : concat children
        ++ [PieceBytes (narStr tokRParen)]
    )
  where
    planChild (entryName, child) = do
      node <- planNode opts (depth + 1) child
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

-- | Plan a regular file, given what the walk read of its mode: the
-- node's structure now, its contents at pull time.  The pieces mirror
-- 'buildNode' on 'NarRegular' exactly, with the contents wire string
-- (length, bytes, padding) deferred.
planRegular :: ExecBitResolver -> WalkEntry -> EntryMode -> IO [PlanPiece]
planRegular resolver entry mode = do
  isExec <- resolveExecBit resolver entry mode
  pure
    [ PieceBytes
        ( narStr tokLParen
            <> narStr tokType
            <> narStr tokRegular
            <> execFlag isExec
            <> narStr tokContents
        ),
      PieceFile entry,
      PieceBytes (narStr tokRParen)
    ]
