-- | Choosing the entries of a cache that nothing has asked for in a long
-- time.
--
-- An entry is a narinfo and the NAR it names.  It is used when its
-- narinfo is stored or served, which the store records
-- ('NovaCache.Store.recordNarInfoServed'), and an entry unused for a
-- retention period has expired unless an entry in use needs it.  A
-- client asks only for the narinfos of the paths it lacks, so a library
-- every client already has goes unasked for while the programs that
-- refer to it are fetched daily: an entry is kept while any entry used
-- within the period refers to it, directly or through others.
--
-- An entry nothing refers to has no such support, so a release that every
-- machine has and none fetches again expires, and so does one a push
-- finds stored and skips without asking for its narinfo.  No entry can be
-- marked as one to keep.
--
-- A request for a NAR is not recorded.  Most never reach the server,
-- since the response may be cached without end.  One that does shows that
-- the entry is in use, by a client that has its narinfo already.
-- 'minimumRetention' covers a client that keeps narinfos for as long as
-- Nix does by default.  One set to keep them longer, or served by a
-- mirror that does, is not seen.
--
-- What cannot be told from an entry in use blocks the choice
-- ('ExpiryBlocked'): a narinfo that cannot be read, since the entries it
-- refers to are unknown, a record of servings that is missing, broken off
-- or shorter than the period, and a store of which nothing was used.
--
-- What is chosen is decided purely ('planExpiry' over an
-- 't:ExpiryScan'); 'scanEntries' is the IO edge that reads the store.
module NovaCache.Expiry
  ( -- * Entries
    Entry (..),
    storedEntry,

    -- * Selection
    defaultRetention,
    minimumRetention,
    ExpiryPlan (..),
    selectExpired,
    ExpiryBlocked (..),
    ExpiryList (..),
    planExpiry,

    -- * Scanning a store
    ExpiryScan (..),
    scanEntries,

    -- * Listing
    listExpired,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (mfilter, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (partitionEithers)
import Data.Foldable (traverse_)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, nominalDay)
import NovaCache.NarInfo (NarInfo (..))
import NovaCache.Reclaim (Unresolved (..), narInfoNarName, storedNarInfo)
import NovaCache.Store
  ( FileStore,
    NarFile (..),
    Servings (..),
    currentServings,
    listNarFiles,
    listNarInfoFiles,
    unbrokenAt,
    useResolution,
    withoutRemoval,
  )
import NovaCache.StorePath (parseStorePathBaseName, storePathHashString)
import System.Directory (getModificationTime)
import System.FilePath (takeFileName)

-- ---------------------------------------------------------------------------
-- Entries
-- ---------------------------------------------------------------------------

-- | What the choice needs to know of an entry.
data Entry = Entry
  { -- | The hash its narinfo is stored under.
    enHash :: !Text,
    enStorePath :: !Text,
    -- | The hashes of the store paths it refers to, itself among them
    -- when it does.
    enReferences :: !(Set Text),
    -- | The file under @nar\/@ its narinfo names.
    enNar :: !Text,
    -- | When its narinfo was last stored or served, as recorded: up to
    -- 'useResolution' before it was.
    enLastUsed :: !UTCTime
  }
  deriving (Eq, Show)

-- | An entry from the hash its narinfo is stored under, when it was last
-- used, and the narinfo's contents or the error reading them.  A
-- reference that is no store path's base name fails it: which entry it
-- means is unknown.
storedEntry :: Text -> UTCTime -> Either IOException ByteString -> Either String Entry
storedEntry hash lastUsed contents = do
  narInfo <- storedNarInfo contents
  nar <- narInfoNarName narInfo
  references <- traverse referencedHash (niReferences narInfo)
  -- Forced with the result, so an entry that is held does not hold the
  -- narinfo's text through fields not yet evaluated.
  pure $!
    Entry
      { enHash = hash,
        enStorePath = T.copy (niStorePath narInfo),
        enReferences = Set.fromList references,
        enNar = nar,
        enLastUsed = lastUsed
      }
  where
    -- A copy, so the entry does not hold the whole narinfo's text.
    referencedHash ref = T.copy . storePathHashString <$> parseStorePathBaseName ref

-- ---------------------------------------------------------------------------
-- Selection
-- ---------------------------------------------------------------------------

-- | How long an entry is kept unused unless a request says otherwise: 90
-- days.
defaultRetention :: NominalDiffTime
defaultRetention = 90 * nominalDay

-- | The shortest retention the server takes: 31 days.
--
-- A Nix client uses a narinfo it was served without asking for it again,
-- for 30 days by default (@narinfo-cache-positive-ttl@), and a proxy can
-- have held it for hours by then, so an entry fetched today may have been
-- asked for a month ago.  A client set to keep narinfos longer needs a
-- longer retention.
minimumRetention :: NominalDiffTime
minimumRetention = 31 * nominalDay

-- | A store's entries, split by whether anything uses them.
data ExpiryPlan = ExpiryPlan
  { -- | Unused for the retention period, and needed by no entry in use.
    epExpired :: ![Entry],
    -- | Unused for the retention period, and needed by an entry in use.
    epNeeded :: ![Entry],
    -- | Used within the retention period.
    epUsed :: ![Entry]
  }
  deriving (Eq, Show)

-- | Split entries by their use in the retention period before the given
-- time, and in the 'useResolution' before that, since an entry can have
-- been used that much later than its record says.  Entries that refer
-- only to each other do not keep each other.
selectExpired :: NominalDiffTime -> UTCTime -> [Entry] -> ExpiryPlan
selectExpired retention now entries =
  ExpiryPlan {epExpired = expired, epNeeded = needed, epUsed = used}
  where
    (unused, used) = partition (\entry -> diffUTCTime now (enLastUsed entry) >= retention + useResolution) entries
    (needed, expired) = partition (\entry -> Set.member (enHash entry) reachable) unused
    reachable = reachableFrom references (map enHash used)
    references = Map.fromList [(enHash entry, enReferences entry) | entry <- entries]

-- | The hashes given and every hash they refer to, directly or through
-- others.
reachableFrom :: Map Text (Set Text) -> [Text] -> Set Text
reachableFrom references = go Set.empty
  where
    go !seen [] = seen
    go !seen (hash : rest)
      | Set.member hash seen = go seen rest
      | otherwise = go (Set.insert hash seen) (Set.toList (Map.findWithDefault Set.empty hash references) ++ rest)

-- | Why entries cannot be chosen.
data ExpiryBlocked
  = -- | What these narinfos refer to is unknown.
    UnreadableEntries !(NonEmpty Unresolved)
  | -- | The store has no record of servings that holds up to the scan, so
    -- an entry in use looks the same as one that is not.
    NoRecord
  | -- | The store has recorded what it serves only since this time, for
    -- less than the retention period.
    RecordTooShort !UTCTime
  | -- | The store holds entries and none was used within the retention
    -- period.  A store nobody uses looks like this, and so does one whose
    -- clock is wrong.
    NothingUsed
  deriving (Eq, Show)

-- | The entries chosen, and what they were chosen by.
data ExpiryList = ExpiryList
  { elPlan :: !ExpiryPlan,
    -- | The size of each stored NAR.
    elNarSizes :: !(Map Text Integer),
    -- | Since when the store has recorded what it serves.
    elRecordedSince :: !UTCTime,
    -- | The server's time, by which uses were judged.
    elTime :: !UTCTime
  }
  deriving (Eq, Show)

-- | Choose the expired entries of a scan, or say why the choice is
-- blocked.
planExpiry :: NominalDiffTime -> ExpiryScan -> Either ExpiryBlocked ExpiryList
planExpiry retention scan = do
  traverse_ (Left . UnreadableEntries) (nonEmpty (esUnreadable scan))
  since <- maybe (Left NoRecord) (Right . svSince) (mfilter (unbrokenAt now) (esServings scan))
  when (diffUTCTime now since < retention) (Left (RecordTooShort since))
  let plan = selectExpired retention now (esEntries scan)
  when (null (epUsed plan) && not (null (epExpired plan))) (Left NothingUsed)
  pure ExpiryList {elPlan = plan, elNarSizes = esNarSizes scan, elRecordedSince = since, elTime = now}
  where
    now = esTime scan

-- ---------------------------------------------------------------------------
-- Scanning a store
-- ---------------------------------------------------------------------------

-- | What a scan read.
data ExpiryScan = ExpiryScan
  { esEntries :: ![Entry],
    -- | The narinfos that are no entry, and why.
    esUnreadable :: ![Unresolved],
    -- | The size of each stored NAR.
    esNarSizes :: !(Map Text Integer),
    -- | The store's record of servings, if it has one.
    esServings :: !(Maybe Servings),
    -- | The time once everything was read.
    esTime :: !UTCTime
  }
  deriving (Eq, Show)

-- | Read a store for 'planExpiry': its narinfos, then its record of
-- servings, so a serving lost while the narinfos are read shows in the
-- record, then the time from @clock@, last so nothing the scan saw is in
-- its future.  A directory that cannot be listed, or a file that cannot
-- be stat'd, fails the scan with its 'IOException'.  The scan takes no
-- gate: its caller holds one, as 'listExpired' does, so nothing is
-- removed while it reads.
scanEntries :: FileStore -> IO UTCTime -> IO ExpiryScan
scanEntries store clock = do
  (unreadable, entries) <- partitionEithers <$> (traverse readEntry =<< listNarInfoFiles store)
  nars <- listNarFiles store
  servings <- currentServings store
  now <- clock
  pure
    ExpiryScan
      { esEntries = entries,
        esUnreadable = unreadable,
        esNarSizes = Map.fromList [(nfName nar, nfSize nar) | nar <- nars],
        esServings = servings,
        esTime = now
      }
  where
    -- Forced per file, so each narinfo's bytes are garbage once its entry
    -- is known.  Its time is read after its contents, so a use while they
    -- are read counts.
    readEntry path = do
      contents <- try (BS.readFile path)
      lastUsed <- getModificationTime path
      let !entry = first (Unresolved path) (storedEntry (T.pack (takeFileName path)) lastUsed contents)
      pure entry

-- ---------------------------------------------------------------------------
-- Listing
-- ---------------------------------------------------------------------------

-- | The entries that have expired, removing nothing.  The scan holds the
-- gate shared, so uploads go on while it reads and no removal does.
--
-- The list is a snapshot: an entry on it can be requested, or referred to
-- by a narinfo stored since, before the caller reads it.  So a removal
-- cannot work from a list: it plans again under
-- 'NovaCache.Store.withRemoval', and reads an entry's time once more
-- before removing it, since a request for a narinfo takes no gate.
listExpired :: FileStore -> NominalDiffTime -> IO UTCTime -> IO (Either ExpiryBlocked ExpiryList)
listExpired store retention clock =
  withoutRemoval store (planExpiry retention <$> scanEntries store clock)
