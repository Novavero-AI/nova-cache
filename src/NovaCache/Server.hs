-- | The Nix binary cache HTTP protocol as a WAI 'Network.Wai.Application'.
--
-- An IO-boundary module like "NovaCache.Store": routing, write
-- authentication, request-body limits, and the narinfo
-- validation\/signing pipeline of a cache server.  Deployment identity
-- stays out of the library: the root page is supplied per deployment via
-- 'scRootResponse' ('defaultRootResponse' otherwise), so the published
-- package carries no operator branding.
--
-- Protocol surface:
--
-- @
-- GET    \/nix-cache-info      cache metadata
-- GET    \/\<hash\>.narinfo      narinfo by store-path hash
-- GET    \/nar\/\<file\>          NAR payload (streamed from disk)
-- GET    \/narinfo-hashes      stored-hash listing (authenticated; push-tool plumbing)
-- PUT    \/\<hash\>.narinfo      validated, checked against its stored NAR, signed, stored (authenticated)
-- PUT    \/nar\/\<file\>          streamed to disk under a size cap (authenticated)
-- DELETE \/\<hash\>.narinfo      narinfo removed, its NAR left for a reclaim (authenticated)
-- GET    \/reclaim             what POST \/reclaim would remove (authenticated)
-- POST   \/reclaim             NARs no narinfo names, and abandoned uploads, removed (authenticated)
-- GET    \/expired             entries nothing has asked for in a while (authenticated)
--
-- POST \/nar\/\<file\>\/uploads              begin a multipart upload (authenticated)
-- PUT  \/nar\/\<file\>\/uploads\/\<id\>\/\<n\>     part n, streamed to disk under the same cap (authenticated)
-- POST \/nar\/\<file\>\/uploads\/\<id\>         join the parts into nar\/\<file\> (authenticated)
-- @
--
-- HEAD is answered wherever GET is: routing treats the two identically
-- and Warp elides the body while keeping the status and headers.
--
-- A multipart upload carries a NAR past a proxy that refuses large
-- request bodies.  Its parts are staged outside @nar\/@ (see
-- "NovaCache.Store"), and the NAR appears there only when the request
-- that completes the upload joins them.
--
-- Removal runs in the server, ordered by the store's gate
-- ("NovaCache.Store"): a narinfo upload holds it from the check of its
-- NAR through its write, and a reclaim ("NovaCache.Reclaim") or a
-- narinfo removal holds it alone, so a narinfo is never stored naming a
-- NAR a reclaim removes.  One server serves a store directory.
module NovaCache.Server
  ( -- * Configuration
    ServerConfig (..),
    defaultRootResponse,
    htmlRootResponse,
    newTTLCache,

    -- * Application
    cacheApp,
    onExceptionResponse,

    -- * Body limits
    maxNarInfoBodySize,
    maxNarBodySize,
    maxUploadTotalsBodySize,

    -- * Multipart upload
    parseUploadTotals,
    renderUploadTotals,

    -- * Reclaim
    parseMinimumAge,

    -- * Expired entries
    parseRetention,

    -- * Handler pieces (exported for tests)
    requireAuth,
    serveNarInfo,
    readBodyLimited,
    withLimitedBody,
    decodeAndValidate,
    narInfoHashMatches,
    signNarInfo,
    renderCacheInfo,

    -- * Stored NAR check
    NarInfoWrite (..),
    storeNarInfo,
    NarClaim (..),
    StoredNar (..),
    NarRefusal (..),
    narUrlFileName,
    narClaim,
    judgeStoredNar,
    renderNarRefusal,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Bifunctor (first)
import Data.ByteArray (constEq)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Either (lefts)
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import Data.Time.Clock (NominalDiffTime, UTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import GHC.Clock (getMonotonicTime)
import qualified Network.HTTP.Types as HTTP
import Network.Wai
  ( Application,
    Request,
    RequestBodyLength (..),
    Response,
    ResponseReceived,
    getRequestBodyChunk,
    pathInfo,
    queryString,
    requestBodyLength,
    requestHeaders,
    requestMethod,
    responseFile,
    responseLBS,
  )
import NovaCache.Expiry
  ( Entry (..),
    ExpiryBlocked (..),
    ExpiryList (..),
    ExpiryPlan (..),
    defaultRetention,
    listExpired,
    minimumRetention,
  )
import NovaCache.Hash (NixHash, formatNixHash, hashFinalize, hashInit, hashUpdate, parseNixHash)
import NovaCache.NarInfo (NarInfo (..), parseNarInfo, renderNarInfo)
import NovaCache.Reclaim
  ( ReclaimBlocked (..),
    ReclaimPlan (..),
    Reclaimed (..),
    StorePlan (..),
    Unresolved (..),
    UploadPlan (..),
    defaultMinimumAge,
    listReclaimable,
    reclaim,
  )
import NovaCache.Signing (SecretKey, sign)
import NovaCache.Store
  ( CacheInfo (..),
    CompletionResult (..),
    FileStore,
    NarFile (..),
    NarInfoRemoveResult (..),
    NarRemoveResult (..),
    NarWriteResult (..),
    PartWriteResult (..),
    ServingLost (..),
    StagedUpload (..),
    UploadId,
    UploadRemoveResult (..),
    UploadTotals (..),
    beginUpload,
    completeUpload,
    getCacheInfo,
    listNarInfoHashes,
    maxUploadParts,
    narFilePath,
    parsePartNumber,
    parseUploadId,
    readNarInfo,
    recordNarInfoServed,
    removeNarInfo,
    renderPartNumber,
    renderUploadId,
    sanitizePath,
    withRemoval,
    withoutRemoval,
    writeNarInfo,
    writeNarStreaming,
    writeUploadPart,
  )
import NovaCache.StorePath (defaultStoreDir, parseStorePath, storePathHashString)
import NovaCache.Validate (validateNarInfo)
import System.FilePath (takeFileName)
import System.IO (IOMode (ReadMode), hPutStrLn, stderr, withBinaryFile)
import System.IO.Error (ioeGetErrorString)

-- ---------------------------------------------------------------------------
-- Constants
-- ---------------------------------------------------------------------------

-- | Maximum narinfo request body - narinfo is small text, so a tight cap.
maxNarInfoBodySize :: Int
maxNarInfoBodySize = 4 * 1024 * 1024 -- 4 MB

-- | Maximum NAR request body.  A real store path's NAR can be very large
-- (toolchains, GHC, LLVM), so this is far higher than the narinfo cap.
-- Uploads stream to disk, so the cap bounds storage abuse, not memory.
maxNarBodySize :: Int
maxNarBodySize = 4 * 1024 * 1024 * 1024 -- 4 GB

-- | Maximum body of the request that completes a multipart upload: two
-- short lines (see 'renderUploadTotals').
maxUploadTotalsBodySize :: Int
maxUploadTotalsBodySize = 1024

-- | Suffix of narinfo request paths (@\/\<hash\>.narinfo@).
narInfoSuffix :: Text
narInfoSuffix = ".narinfo"

-- | First path segment of NAR request paths (@\/nar\/\<file\>@).
narRouteSegment :: Text
narRouteSegment = "nar"

-- | Path segment under @\/nar\/\<file\>@ that holds the file's multipart
-- uploads.
uploadsRouteSegment :: Text
uploadsRouteSegment = "uploads"

-- | Path of the reclaim: @GET@ lists, @POST@ removes.
reclaimRouteSegment :: Text
reclaimRouteSegment = "reclaim"

-- | The query parameter that sets a reclaim's minimum age, in whole
-- hours.
minAgeHoursParam :: Text
minAgeHoursParam = "min-age-hours"

-- | Path of the list of expired entries.
expiredRouteSegment :: Text
expiredRouteSegment = "expired"

-- | The query parameter that sets how long an entry is kept unused, in
-- whole hours.
retentionHoursParam :: Text
retentionHoursParam = "retention-hours"

secondsPerHour :: NominalDiffTime
secondsPerHour = 3600

-- | Bytes read per step while hashing a stored NAR.
storedNarReadBytes :: Int
storedNarReadBytes = 128 * 1024

-- ---------------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------------

-- | Server configuration: the store, the write credential, the signing
-- key, and the deployment's root page.
data ServerConfig = ServerConfig
  { scStore :: !FileStore,
    -- | Write API key.  'Nothing' permits unauthenticated writes (open
    -- mode); arming it with an empty key is the embedder's bug to
    -- prevent - an empty bearer token would then authenticate.
    scApiKey :: !(Maybe ByteString),
    -- | Narinfo signing key.  'Nothing' stores uploads unsigned.
    scSigningKey :: !(Maybe SecretKey),
    -- | Response for @GET \/@, recomputed per request so it can carry
    -- live stats.  Branding belongs to the embedding executable, never
    -- this library.
    scRootResponse :: !(IO Response)
  }

-- | Root response for embedders that do not supply a landing page:
-- enough for a human to identify the service, nothing else.
defaultRootResponse :: IO Response
defaultRootResponse =
  pure (responseLBS HTTP.status200 textHeaders "nova-cache: a Nix binary cache\n")

-- | Root response serving a deployment's own HTML page, such as a page
-- about the cache, as the embedder read it.
htmlRootResponse :: ByteString -> IO Response
htmlRootResponse page = pure (responseLBS HTTP.status200 htmlHeaders (BL.fromStrict page))

-- | Memoize an action's result for a time-to-live, in seconds
-- (monotonic clock, so wall-time jumps cannot starve the refresh).
--
-- An unauthenticated route must do bounded work per request: a root
-- response that counts the store, for example, must not scan the whole
-- narinfo directory per hit.  Wrap the expensive read once at startup
-- and hand the returned action to 'scRootResponse'.
--
-- Concurrent requests near expiry may run the action more than once;
-- the last write wins.  Acceptable for idempotent reads, which is the
-- intended use.
newTTLCache :: Double -> IO a -> IO (IO a)
newTTLCache ttlSeconds action = do
  ref <- newIORef Nothing
  pure $ do
    now <- getMonotonicTime
    cached <- readIORef ref
    case cached of
      Just (refreshedAt, held) | now - refreshedAt < ttlSeconds -> pure held
      _ -> do
        fresh <- action
        writeIORef ref (Just (now, fresh))
        pure fresh

-- ---------------------------------------------------------------------------
-- WAI application
-- ---------------------------------------------------------------------------

-- | WAI application implementing the Nix binary cache HTTP protocol.
cacheApp :: ServerConfig -> Application
cacheApp cfg req respond = case (routeMethod, pathInfo req) of
  -- GET / - the deployment's page (protocol lives at the other routes)
  ("GET", []) ->
    respond =<< scRootResponse cfg
  -- GET /nix-cache-info
  ("GET", ["nix-cache-info"]) ->
    respond (responseLBS HTTP.status200 textHeaders (BL.fromStrict (renderCacheInfo (scStore cfg))))
  -- GET /narinfo-hashes - push-tool plumbing: it enumerates the whole
  -- store (something the public protocol deliberately never offers) and
  -- lists a directory per hit, so it is gated behind the write key and
  -- marked uncacheable.
  ("GET", ["narinfo-hashes"]) ->
    requireAuth cfg req respond $ do
      hashes <- listNarInfoHashes (scStore cfg)
      let body = TE.encodeUtf8 (T.unlines hashes)
      respond (responseLBS HTTP.status200 uncachedHeaders (BL.fromStrict body))
  -- GET /reclaim, POST /reclaim - store maintenance, read across the
  -- whole store, so authenticated like the hash listing
  ("GET", [segment])
    | segment == reclaimRouteSegment ->
        requireAuth cfg req respond (reclaimRequest cfg req respond ListReclaimable)
  ("POST", [segment])
    | segment == reclaimRouteSegment ->
        requireAuth cfg req respond (reclaimRequest cfg req respond RemoveReclaimable)
  -- GET /expired - read across the whole store, so authenticated too
  ("GET", [segment])
    | segment == expiredRouteSegment ->
        requireAuth cfg req respond (expiredRequest cfg req respond)
  -- GET /<hash>.narinfo
  ("GET", [hashNarinfo])
    | Just hashKey <- T.stripSuffix narInfoSuffix hashNarinfo ->
        serveNarInfo cfg req respond hashKey getCurrentTime
  -- GET /nar/<file> - handed to the transport layer as a file so the
  -- OS streams it; a multi-GB NAR never transits the Haskell heap.
  ("GET", segments)
    | Just fileName <- narRoute segments -> do
        found <- narFilePath (scStore cfg) fileName
        case found of
          Just path ->
            respond (responseFile HTTP.status200 octetHeaders path Nothing)
          Nothing ->
            respond notFound
  -- PUT /<hash>.narinfo (auth required, validated)
  ("PUT", [hashNarinfo])
    | Just hashKey <- T.stripSuffix narInfoSuffix hashNarinfo ->
        requireAuth cfg req respond $
          withLimitedBody maxNarInfoBodySize req respond (putNarInfo cfg req respond hashKey)
  -- PUT /nar/<file> (auth required, streamed)
  ("PUT", segments)
    | Just fileName <- narRoute segments ->
        requireAuth cfg req respond (putNar cfg req respond fileName)
  -- DELETE /<hash>.narinfo (auth required)
  ("DELETE", [hashNarinfo])
    | Just hashKey <- T.stripSuffix narInfoSuffix hashNarinfo ->
        requireAuth cfg req respond (deleteNarInfo cfg req respond hashKey)
  -- /nar/<file>/uploads... - multipart upload (auth required)
  (method, segments)
    | Just route <- uploadRoute segments ->
        uploadRequest cfg req respond method route
  -- Fallback
  _ ->
    respond notFound
  where
    -- HEAD is served as GET: the handlers build the same response and
    -- Warp elides the body while keeping status, headers, and the
    -- computed Content-Length.
    routeMethod =
      if requestMethod req == HTTP.methodHead
        then HTTP.methodGet
        else requestMethod req

-- | The file a @\/nar\/\<file\>@ request path names.
narRoute :: [Text] -> Maybe Text
narRoute [segment, fileName] | segment == narRouteSegment = Just fileName
narRoute _ = Nothing

-- | Serve a narinfo, recording its use at the time from @clock@, which is
-- what the choice of expired entries rests on.  A use that cannot be
-- recorded is logged, with what became of the record, and does not keep
-- the narinfo from the client.
serveNarInfo :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> Text -> IO UTCTime -> IO ResponseReceived
serveNarInfo cfg req respond hashKey clock = do
  stored <- readNarInfo (scStore cfg) hashKey
  case stored of
    Nothing -> respond notFound
    Just content -> do
      recorded <- recordNarInfoServed (scStore cfg) hashKey clock
      either (logWarn req . lostMessage) pure recorded
      respond (responseLBS HTTP.status200 narInfoHeaders (BL.fromStrict content))
  where
    lostMessage (RecordBegunAgain err) =
      "SERVINGLOST: the record of servings begins again: " <> show err
    lostMessage (RecordBroken err unwritten) =
      "SERVINGLOST: the record of servings is wrong from here and could not begin again: "
        <> show err
        <> "; "
        <> show unwritten

-- | Validate a narinfo upload, check it against the NAR it names, then
-- sign and store it.  A narinfo for a path the cache holds replaces it,
-- and the NAR the old one named stays until a reclaim finds nothing
-- naming it.  A stored NAR that cannot be read is the server's own
-- failure, a 500 like a signing failure, with the exception logged and
-- kept out of the response.
putNarInfo :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> Text -> ByteString -> IO ResponseReceived
putNarInfo cfg req respond hashKey body = case decodeAndValidate body of
  Left err -> do
    logWarn req ("INVALID: " <> T.unpack err)
    respond (badRequest err)
  Right ni
    | not (narInfoHashMatches hashKey ni) -> do
        logWarn req "HASHMISMATCH"
        respond (badRequest "narinfo StorePath hash does not match request")
    | otherwise -> case narClaim ni of
        Left refusal -> refuseNar req respond refusal
        Right claim -> do
          written <- storeNarInfo (scStore cfg) (signNarInfo (scSigningKey cfg)) hashKey ni claim
          case written of
            NarInfoWritten -> respond okResponse
            NarInfoRefused refusal -> refuseNar req respond refusal
            NarInfoNarUnreadable err -> do
              logWarn req ("NARREAD: " <> show err)
              respond (responseLBS HTTP.status500 textHeaders (textBody ("NAR " <> narPath (ncFileName claim) <> " could not be read")))
            NarInfoSignFailed err -> do
              logWarn req ("SIGNFAIL: " <> err)
              respond (responseLBS HTTP.status500 textHeaders "signing failed")
            NarInfoBadKey -> badPath req respond

-- | Remove a narinfo, holding the gate alone as every removal does.  A
-- hash the store could not hold is refused before the gate, so it never
-- holds up an upload.
deleteNarInfo :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> Text -> IO ResponseReceived
deleteNarInfo cfg req respond hashKey = case sanitizePath hashKey of
  Nothing -> badPath req respond
  Just _ -> do
    result <- withRemoval (scStore cfg) (removeNarInfo (scStore cfg) hashKey)
    removed result
  where
    removed result = case result of
      NarInfoRemoved -> respond okResponse
      NarInfoAbsent -> respond notFound
      NarInfoRemoveBadPath -> badPath req respond
      NarInfoRemoveFailed err -> do
        logWarn req ("NARINFOREMOVE: " <> show err)
        respond (responseLBS HTTP.status500 textHeaders "narinfo could not be removed")

-- | Stream a NAR upload into the store.  A declared @Content-Length@ over
-- the cap is refused before reading anything; chunked or lying transfers
-- are cut off by the store's running size check, so memory and storage
-- stay bounded either way.
putNar :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> Text -> IO ResponseReceived
putNar cfg req respond fileName = refuseDeclaredOver maxNarBodySize req respond $ do
  result <- writeNarStreaming (scStore cfg) fileName maxNarBodySize (getRequestBodyChunk req)
  case result of
    NarWriteOk -> respond okResponse
    NarWriteTooLarge -> overLimit req respond
    NarWriteBadPath -> badPath req respond

-- ---------------------------------------------------------------------------
-- Multipart upload
-- ---------------------------------------------------------------------------

-- | A request path under @\/nar\/\<file\>\/uploads@.
data UploadRoute
  = -- | @\/nar\/\<file\>\/uploads@, where an upload of the file begins.
    UploadsOf !Text
  | -- | @\/nar\/\<file\>\/uploads\/\<id\>@, one upload. (file, id)
    UploadOf !Text !Text
  | -- | @\/nar\/\<file\>\/uploads\/\<id\>\/\<n\>@, one part of it.
    -- (file, id, part number)
    PartOf !Text !Text !Text

-- | The upload request a path names.  A NAR's name holds no @\/@, so no
-- such path names a file under @nar\/@.
uploadRoute :: [Text] -> Maybe UploadRoute
uploadRoute (segment : fileName : uploads : rest)
  | segment == narRouteSegment && uploads == uploadsRouteSegment = case rest of
      [] -> Just (UploadsOf fileName)
      [uploadId] -> Just (UploadOf fileName uploadId)
      [uploadId, part] -> Just (PartOf fileName uploadId part)
      _ -> Nothing
uploadRoute _ = Nothing

-- | Answer a request under @\/nar\/\<file\>\/uploads@, each one
-- authenticated as the other writes are.
uploadRequest :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> HTTP.Method -> UploadRoute -> IO ResponseReceived
uploadRequest cfg req respond method route = case (method, route) of
  ("POST", UploadsOf fileName) ->
    authed (beginNarUpload cfg req respond fileName)
  ("PUT", PartOf fileName rawId rawPart) ->
    authed (withUpload req respond fileName rawId (putNarPart cfg req respond fileName rawPart))
  ("POST", UploadOf fileName rawId) ->
    authed (withUpload req respond fileName rawId (completeNarUpload cfg req respond fileName))
  _ -> respond notFound
  where
    authed = requireAuth cfg req respond

-- | Run an action on the upload a request names: 400 when the NAR's name
-- is not one the store admits, 404 when the id is not one the server
-- issues.
withUpload :: Request -> (Response -> IO ResponseReceived) -> Text -> Text -> (UploadId -> IO ResponseReceived) -> IO ResponseReceived
withUpload req respond fileName rawId action = case (sanitizePath fileName, parseUploadId rawId) of
  (Nothing, _) -> badPath req respond
  (Just _, Nothing) -> unknownUpload req respond fileName rawId
  (Just _, Just uid) -> action uid

-- | Begin a multipart upload: 201, with the upload's id as the body and
-- its path in @Location@.  The path is relative to the request's, so it
-- stays right when the cache is served under a path prefix.
beginNarUpload :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> Text -> IO ResponseReceived
beginNarUpload cfg req respond fileName = do
  begun <- beginUpload (scStore cfg) fileName
  case begun of
    Nothing -> badPath req respond
    Just uid ->
      let location = TE.encodeUtf8 (uploadsRouteSegment <> "/" <> renderUploadId uid)
       in respond
            ( responseLBS
                HTTP.status201
                ((HTTP.hLocation, location) : textHeaders)
                (textBody (renderUploadId uid <> "\n"))
            )

-- | Stream one part of an upload to disk.  A declared @Content-Length@
-- over the NAR cap is refused before anything is read, as for a whole
-- NAR; otherwise the store's running check holds the part, with the
-- parts the upload holds, to the same cap.
putNarPart :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> Text -> Text -> UploadId -> IO ResponseReceived
putNarPart cfg req respond fileName rawPart uid = case parsePartNumber rawPart of
  Nothing -> do
    logWarn req "BADPART"
    respond (badRequest ("part number must be a whole number from 1 to " <> showText maxUploadParts))
  Just part -> refuseDeclaredOver maxNarBodySize req respond $ do
    result <- writeUploadPart (scStore cfg) fileName uid part maxNarBodySize (getRequestBodyChunk req)
    case result of
      PartWritten -> respond okResponse
      PartTooLarge -> overLimit req respond
      PartOutOfOrder held ->
        refuseConflict
          req
          respond
          ( "upload of "
              <> narPath fileName
              <> " holds "
              <> counted held "part"
              <> ", so the next is part "
              <> showText (held + 1)
              <> ", not part "
              <> renderPartNumber part
          )
      PartUploadUnknown -> unknownUpload req respond fileName (renderUploadId uid)
      PartBadPath -> badPath req respond

-- | Complete an upload from the totals its body declares.
completeNarUpload :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> Text -> UploadId -> IO ResponseReceived
completeNarUpload cfg req respond fileName uid =
  withLimitedBody maxUploadTotalsBodySize req respond $ \body -> case parseUploadTotals body of
    Left err -> do
      logWarn req ("BADTOTALS: " <> T.unpack err)
      respond (badRequest err)
    Right totals -> do
      result <- completeUpload (scStore cfg) fileName uid maxNarBodySize totals
      case result of
        UploadCompleted -> respond okResponse
        UploadCompletedStagingKept err -> do
          logWarn req ("STAGINGKEPT: " <> show err)
          respond okResponse
        CompletionPartsMismatch declared held ->
          refuseConflict req respond ("upload of " <> narPath fileName <> " holds " <> counted held "part" <> ", Parts is " <> showText declared)
        CompletionSizeMismatch declared joined ->
          refuseConflict req respond ("upload of " <> narPath fileName <> " joins to " <> showText joined <> " bytes, FileSize is " <> showText declared)
        CompletionTooLarge declared -> do
          logWarn req "OVERLIMIT"
          respond
            ( responseLBS
                HTTP.status413
                textHeaders
                (textBody ("FileSize " <> showText declared <> " is over the " <> showText maxNarBodySize <> " bytes a NAR may hold"))
            )
        CompletionUploadUnknown -> unknownUpload req respond fileName (renderUploadId uid)
        CompletionBadPath -> badPath req respond

-- | A count with its noun: @1 part@, @2 parts@.
counted :: (Show a, Eq a, Num a) => a -> Text -> Text
counted 1 noun = "1 " <> noun
counted n noun = showText n <> " " <> noun <> "s"

-- | Keys of the body that completes an upload.
partsKey, fileSizeKey :: Text
partsKey = "Parts"
fileSizeKey = "FileSize"

-- | Separates a key from its value, as in a narinfo.
fieldSeparator :: Text
fieldSeparator = ": "

-- | Digits in a whole number a request declares, a size or an age in
-- hours: at most a uint64's 20, as for a narinfo's FileSize.  The length
-- is bounded before the parse, so an overlong number costs nothing to
-- refuse; a size past 'maxNarBodySize' is refused when the upload is
-- completed.
maxWholeNumberDigits :: Int
maxWholeNumberDigits = 20

-- | The body that completes an upload: how many parts it holds and how
-- many bytes they join to, as @Parts@ and @FileSize@ lines in narinfo's
-- @Key: value@ form.
renderUploadTotals :: UploadTotals -> ByteString
renderUploadTotals totals =
  TE.encodeUtf8 $
    T.unlines
      [ partsKey <> fieldSeparator <> renderPartNumber (utParts totals),
        fileSizeKey <> fieldSeparator <> showText (utFileSize totals)
      ]

-- | Read the body that completes an upload: a @Parts@ line and a
-- @FileSize@ line, in either order, each once, each value in canonical
-- decimal.  Any other line is refused rather than skipped, so a field a
-- client means to have checked is never silently ignored.
parseUploadTotals :: ByteString -> Either Text UploadTotals
parseUploadTotals body = do
  text <- first (const "completion body is not valid UTF-8") (TE.decodeUtf8' body)
  fields <- traverse splitField (T.lines text)
  parts <- field partsKey fields >>= orRefuse ("Parts must be a whole number from 1 to " <> showText maxUploadParts) . parsePartNumber
  size <- field fileSizeKey fields >>= orRefuse "FileSize must be a whole number of bytes" . parseWholeNumber
  pure UploadTotals {utParts = parts, utFileSize = size}
  where
    splitField line = case T.stripPrefix fieldSeparator <$> T.breakOn fieldSeparator line of
      (key, Just value)
        | key `elem` [partsKey, fileSizeKey] -> Right (key, value)
        | otherwise -> Left ("completion body has an unknown field " <> key)
      (_, Nothing) -> Left ("completion body line is not Key: value: " <> line)
    field key fields = case [value | (named, value) <- fields, named == key] of
      [value] -> Right value
      [] -> Left ("completion body has no " <> key <> " line")
      _ -> Left ("completion body has more than one " <> key <> " line")
    orRefuse msg = maybe (Left msg) Right

-- | A whole number in canonical decimal: digits only, with no sign and
-- no leading zero.
parseWholeNumber :: Text -> Maybe Integer
parseWholeNumber txt
  | T.length txt > maxWholeNumberDigits = Nothing
  | otherwise = case TR.decimal txt of
      Right (n, _) | showText n == txt -> Just n
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Reclaim
-- ---------------------------------------------------------------------------

-- | Whether a reclaim request lists or removes.
data ReclaimMode = ListReclaimable | RemoveReclaimable

-- | Answer @GET \/reclaim@, which lists what @POST \/reclaim@ would
-- remove, or @POST \/reclaim@, which removes it, at the minimum age the
-- query sets ('parseMinimumAge'), with a report in plain text.  A
-- blocked run is a 409 naming what blocks it, and a removal that fails
-- makes the report a 500.  A store that cannot be scanned is the
-- server's own failure, logged and kept out of the response.
reclaimRequest :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> ReclaimMode -> IO ResponseReceived
reclaimRequest cfg req respond mode = case parseMinimumAge (queryString req) of
  Left err -> do
    logWarn req ("BADQUERY: " <> T.unpack err)
    respond (badRequest err)
  Right minimumAge -> do
    result <- try (run minimumAge)
    case result of
      Left err -> do
        logWarn req ("RECLAIMSCAN: " <> show (err :: IOException))
        respond (responseLBS HTTP.status500 textHeaders "the store could not be scanned")
      Right (Left blocked) -> do
        logWarn req "RECLAIMBLOCKED"
        respond (responseLBS HTTP.status409 uncachedHeaders (textLines (renderBlocked blocked)))
      Right (Right (status, report)) ->
        respond (responseLBS status uncachedHeaders (textLines (("minimum age: " <> counted (wholeHours minimumAge) "hour") : report)))
  where
    store = scStore cfg
    run minimumAge = case mode of
      ListReclaimable -> fmap renderPlan <$> listReclaimable store minimumAge getCurrentTime
      RemoveReclaimable -> fmap renderReclaimed <$> reclaim store minimumAge getCurrentTime

-- | A reclaim's minimum age from its request's query: 'defaultMinimumAge'
-- with no query, or @min-age-hours@ ('parseHours').
parseMinimumAge :: HTTP.Query -> Either Text NominalDiffTime
parseMinimumAge = parseHours minAgeHoursParam defaultMinimumAge

-- | A length of time from a request's query: the given default with no
-- query, or the named parameter given once, as a whole number of hours
-- in canonical decimal.  Any other parameter is refused rather than
-- ignored, so a misspelled one never runs a removal at an age the
-- operator did not choose.
parseHours :: Text -> NominalDiffTime -> HTTP.Query -> Either Text NominalDiffTime
parseHours param byDefault query = case query of
  [] -> Right byDefault
  [(key, Just value)]
    | key == TE.encodeUtf8 param,
      Right digits <- TE.decodeUtf8' value,
      Just hours <- parseWholeNumber digits ->
        Right (fromInteger hours * secondsPerHour)
  _ -> Left ("the query takes one parameter, " <> param <> ", a whole number of hours")

-- | Whole hours in a time 'parseHours' read.
wholeHours :: NominalDiffTime -> Integer
wholeHours age = floor (age / secondsPerHour)

-- | What a listing finds: each NAR and upload a removal would take, then
-- the totals.
renderPlan :: StorePlan -> (HTTP.Status, [Text])
renderPlan plan =
  ( HTTP.status200,
    map (("unreferenced: " <>) . describeNar) nars
      ++ map (("abandoned: " <>) . describeUpload) uploads
      ++ ["eligible: " <> reclaimTotals nars uploads, keptLine plan]
  )
  where
    nars = rpEligible (spNars plan)
    uploads = upEligible (spUploads plan)

-- | What a removal did, each NAR and upload in turn, then the totals:
-- 500 when any removal failed.
renderReclaimed :: Reclaimed -> (HTTP.Status, [Text])
renderReclaimed done =
  ( if null failures then HTTP.status200 else HTTP.status500,
    map (either id id) outcomes
      ++ ["reclaimed: " <> reclaimTotals removedNars removedUploads, keptLine (rdPlan done)]
  )
  where
    outcomes = map narOutcome (rdNars done) ++ map uploadOutcome (rdUploads done)
    failures = lefts outcomes
    removedNars = [nar | (nar, NarRemoved) <- rdNars done]
    removedUploads = [upload | (upload, UploadRemoved) <- rdUploads done]
    narOutcome (nar, outcome) = case outcome of
      NarRemoved -> Right ("removed: " <> describeNar nar)
      NarRemoveFailed err -> Left (failed (narPath (nfName nar)) (T.pack (ioeGetErrorString err)))
      NarRemoveBadPath -> Left (failed (narPath (nfName nar)) "not a name the store holds")
    uploadOutcome (upload, outcome) = case outcome of
      UploadRemoved -> Right ("removed: " <> describeUpload upload)
      UploadRemoveFailed err -> Left (failed (uploadPath upload) (T.pack (ioeGetErrorString err)))
      UploadRemoveBadPath -> Left (failed (uploadPath upload) "not a name the store holds")
    failed path reason = "failed: " <> path <> ": " <> reason

-- | What blocks a reclaim, in a 409's body.
renderBlocked :: ReclaimBlocked -> [Text]
renderBlocked (UnresolvedNarInfos unresolved) =
  unresolvedLines unresolved
    ++ [ counted (length unresolved) "unresolved narinfo"
           <> ": a reclaim removes nothing while one is unresolved, since the NAR it names"
           <> " would look unreferenced.  Replace or delete each and try again."
       ]
renderBlocked NoNarInfos =
  [ "the store holds NARs and no narinfo: a reclaim removes nothing, since a store that lost"
      <> " its narinfos looks the same as one whose every NAR is unreferenced.  Restore the"
      <> " narinfos; if none was referenced, stop the server and remove the NARs."
  ]

-- | A line to each narinfo that blocks a run, with the reason.
unresolvedLines :: NonEmpty Unresolved -> [Text]
unresolvedLines = map unresolvedLine . toList
  where
    unresolvedLine u =
      "unresolved: " <> T.pack (takeFileName (unresolvedPath u)) <> narInfoSuffix <> ": " <> T.pack (unresolvedReason u)

-- | How many NARs and abandoned uploads, and how many bytes each hold.
reclaimTotals :: [NarFile] -> [StagedUpload] -> Text
reclaimTotals nars uploads =
  counted (length nars) "NAR"
    <> ", "
    <> counted (sum (map nfSize nars)) "byte"
    <> "; "
    <> counted (length uploads) "abandoned upload"
    <> ", "
    <> counted (sum (map suSize uploads)) "byte"

-- | What a run keeps for its age.
keptLine :: StorePlan -> Text
keptLine plan =
  "kept, younger than the minimum age: "
    <> counted (length (rpTooYoung (spNars plan))) "NAR"
    <> ", "
    <> counted (length (upTooYoung (spUploads plan))) "upload"

describeNar :: NarFile -> Text
describeNar nar = narPath (nfName nar) <> " (" <> counted (nfSize nar) "byte" <> ")"

describeUpload :: StagedUpload -> Text
describeUpload upload = uploadPath upload <> " (" <> counted (suSize upload) "byte" <> ")"

-- | The request path, relative to the cache root, that names an upload.
uploadPath :: StagedUpload -> Text
uploadPath upload =
  narPath (suFileName upload) <> "/" <> uploadsRouteSegment <> "/" <> renderUploadId (suUploadId upload)

-- ---------------------------------------------------------------------------
-- Expired entries
-- ---------------------------------------------------------------------------

-- | Answer @GET \/expired@ with the entries unused for the retention
-- period the query sets ('parseRetention') that no entry in use needs,
-- as a report in plain text.  It removes nothing.  A list that cannot
-- be made is a 409 saying why, as it is while nothing notes the store's
-- record of servings ('NovaCache.Store.withServingsNoted'), and a store
-- that cannot be scanned is the server's own failure, as for a reclaim.
expiredRequest :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived
expiredRequest cfg req respond = case parseRetention (queryString req) of
  Left err -> do
    logWarn req ("BADQUERY: " <> T.unpack err)
    respond (badRequest err)
  Right retention -> do
    result <- try (listExpired (scStore cfg) retention getCurrentTime)
    case result of
      Left err -> do
        logWarn req ("EXPIREDSCAN: " <> show (err :: IOException))
        respond (responseLBS HTTP.status500 textHeaders "the store could not be scanned")
      Right (Left blocked) -> do
        logWarn req "EXPIREDBLOCKED"
        respond (responseLBS HTTP.status409 uncachedHeaders (textLines (renderExpiryBlocked retention blocked)))
      Right (Right list) ->
        respond (responseLBS HTTP.status200 uncachedHeaders (textLines (renderExpired retention list)))

-- | How long an entry is kept unused, from a request's query:
-- 'defaultRetention' with no query, or @retention-hours@ ('parseHours'),
-- which is at least 'minimumRetention'.
parseRetention :: HTTP.Query -> Either Text NominalDiffTime
parseRetention query = do
  retention <- parseHours retentionHoursParam defaultRetention query
  when (retention < minimumRetention) $
    Left (retentionHoursParam <> " must be at least " <> showText (wholeHours minimumRetention))
  pure retention

-- | The report on expired entries: the times they were judged by, the
-- entries, the longest unused first, then the totals.  The NARs counted
-- are those only expired entries name, which are what a removal would
-- free.
renderExpired :: NominalDiffTime -> ExpiryList -> [Text]
renderExpired retention list =
  [ "server time: " <> renderTime (elTime list),
    "recorded since: " <> renderTime (elRecordedSince list),
    retentionLine retention
  ]
    ++ map expiredLine (sortOn enLastUsed (epExpired plan))
    ++ [ "expired: "
           <> counted (length (epExpired plan)) "path"
           <> "; "
           <> counted (Map.size freed) "NAR"
           <> ", "
           <> counted (sum freed) "byte",
         "kept: "
           <> counted (length (epUsed plan)) "path"
           <> " used within the retention, "
           <> counted (length (epNeeded plan)) "path"
           <> " those refer to"
       ]
  where
    plan = elPlan list
    expiredLine entry = "expired: " <> enStorePath entry <> " (last used " <> renderTime (enLastUsed entry) <> ")"
    freed = Map.restrictKeys (elNarSizes list) (Set.difference (narsOf (epExpired plan)) (narsOf (epUsed plan ++ epNeeded plan)))
    narsOf = Set.fromList . map enNar

-- | What keeps expired entries from being listed, in a 409's body.
renderExpiryBlocked :: NominalDiffTime -> ExpiryBlocked -> [Text]
renderExpiryBlocked _ (UnreadableEntries unreadable) =
  unresolvedLines unreadable
    ++ [ counted (length unreadable) "unresolved narinfo"
           <> ": no entry is listed while one is unresolved, since what it refers to"
           <> " would look unused.  Replace or delete each and try again."
       ]
renderExpiryBlocked _ NoRecord =
  [ "the store has no unbroken record of what it serves, so an entry in use would look unused.  The"
      <> " server notes one while it runs, and logs why when it cannot."
  ]
renderExpiryBlocked retention (RecordTooShort since) =
  [ retentionLine retention,
    "the store has recorded what it serves since "
      <> renderTime since
      <> ", which is less than the retention ago: an entry in use before that would look unused."
  ]
renderExpiryBlocked retention NothingUsed =
  [ retentionLine retention,
    "no entry was used within the retention: none is listed, since a server whose clock is wrong"
      <> " finds the same as one whose every entry is unused."
  ]

retentionLine :: NominalDiffTime -> Text
retentionLine retention = "retention: " <> counted (wholeHours retention) "hour"

-- | A time in UTC, to the second.
renderTime :: UTCTime -> Text
renderTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

-- ---------------------------------------------------------------------------
-- Validation pipeline
-- ---------------------------------------------------------------------------

-- | Decode a raw narinfo body and validate it in a single pure pipeline.
--
-- Composes UTF-8 decoding, narinfo parsing, and field validation. Returns
-- the validated 't:NarInfo' on success, or a user-facing error message.
decodeAndValidate :: ByteString -> Either Text NarInfo
decodeAndValidate body = do
  decoded <- first (const "request body is not valid UTF-8") (TE.decodeUtf8' body)
  ni <- first T.pack (parseNarInfo decoded)
  first (T.unlines . map (T.pack . show)) (validateNarInfo ni)

-- | Whether the narinfo's declared StorePath actually carries the requested
-- hash - so an authenticated writer cannot store a narinfo describing path X
-- under path Y's key (a cache-poisoning / confused-deputy shape).
narInfoHashMatches :: Text -> NarInfo -> Bool
narInfoHashMatches hashKey ni =
  case parseStorePath defaultStoreDir (niStorePath ni) of
    Right sp -> storePathHashString sp == hashKey
    Left _ -> False

-- ---------------------------------------------------------------------------
-- Stored NAR check
-- ---------------------------------------------------------------------------

-- | What a narinfo declares about the NAR its URL names: the file's name
-- under @nar\/@, and the size and SHA-256 it must have.
data NarClaim = NarClaim
  { ncFileName :: !Text,
    ncFileSize :: !Integer,
    ncFileHash :: !NixHash
  }
  deriving (Eq, Show)

-- | A stored NAR as read: its size in bytes and its SHA-256.
data StoredNar = StoredNar
  { snSize :: !Integer,
    snHash :: !NixHash
  }
  deriving (Eq, Show)

-- | Why a narinfo is refused over the NAR its URL names.
data NarRefusal
  = -- | The URL names no file this cache serves under @nar\/@.
    NarUrlNotServed !Text
  | -- | No FileSize, so a short NAR could not be told from a whole one.
    NarFileSizeUndeclared
  | -- | No FileHash, so a NAR of the right size and the wrong content
    -- could not be told from the right one.
    NarFileHashUndeclared
  | -- | The FileHash does not parse. (raw value, parse error)
    NarFileHashInvalid !Text !String
  | -- | No file is stored under the name.
    NarNotStored !Text
  | -- | The stored file has another size. (name, declared, stored)
    NarSizeMismatch !Text !Integer !Integer
  | -- | The stored file has other content. (name, declared, stored)
    NarHashMismatch !Text !NixHash !NixHash
  deriving (Eq, Show)

-- | The file under @nar\/@ a GET for a narinfo's URL is routed to.
-- Upstream requests a relative URL at the cache URI joined by a slash,
-- and Warp cuts the request target at its first @?@ and splits and percent-decodes the path with
-- 'HTTP.decodePathSegments' into 'pathInfo', which is what
-- 'HTTP.decodePath' does to the same bytes.  An absolute URL is fetched
-- from its own host, and resolves here to segments no route matches.
narUrlFileName :: Text -> Maybe Text
narUrlFileName url = narRoute (fst (HTTP.decodePath ("/" <> TE.encodeUtf8 url)))

-- | Read what a narinfo declares about its NAR.  A writer that omits
-- FileSize or FileHash is refused rather than half-checked: upstream's
-- @nix copy@ and nova-nix's push both always
-- send them, and the signature this cache adds does not cover them, so
-- they are the only record of which file the narinfo describes.
narClaim :: NarInfo -> Either NarRefusal NarClaim
narClaim ni = do
  fileName <- maybe (Left (NarUrlNotServed (niUrl ni))) Right (narUrlFileName (niUrl ni) >>= storable)
  fileSize <- maybe (Left NarFileSizeUndeclared) Right (niFileSize ni)
  declaredHash <- maybe (Left NarFileHashUndeclared) Right (niFileHash ni)
  fileHash <- first (NarFileHashInvalid declaredHash) (parseNixHash declaredHash)
  pure NarClaim {ncFileName = fileName, ncFileSize = fileSize, ncFileHash = fileHash}
  where
    -- The router percent-decodes leniently, but every name the store
    -- admits is ASCII, so bytes that are not UTF-8 never name a file.
    storable name = name <$ sanitizePath name

-- | Accept the stored NAR only when it is the file the narinfo declares:
-- present, FileSize bytes long, and hashing to FileHash.
judgeStoredNar :: NarClaim -> Maybe StoredNar -> Either NarRefusal ()
judgeStoredNar claim stored = case stored of
  Nothing -> Left (NarNotStored name)
  Just (StoredNar size digest)
    | size /= ncFileSize claim -> Left (NarSizeMismatch name (ncFileSize claim) size)
    | digest /= ncFileHash claim -> Left (NarHashMismatch name (ncFileHash claim) digest)
    | otherwise -> Right ()
  where
    name = ncFileName claim

-- | The message a refused narinfo upload answers with.
renderNarRefusal :: NarRefusal -> Text
renderNarRefusal refusal = case refusal of
  NarUrlNotServed url ->
    "narinfo URL " <> url <> " does not name a file under " <> narRouteSegment <> "/"
  NarFileSizeUndeclared ->
    "narinfo declares no FileSize to check its NAR against"
  NarFileHashUndeclared ->
    "narinfo declares no FileHash to check its NAR against"
  NarFileHashInvalid raw err ->
    "narinfo FileHash " <> raw <> " does not parse: " <> T.pack err
  NarNotStored name ->
    "NAR " <> narPath name <> " is not stored; upload it before its narinfo"
  NarSizeMismatch name declared stored ->
    "NAR " <> narPath name <> " is " <> showText stored <> " bytes, narinfo FileSize is " <> showText declared
  NarHashMismatch name declared stored ->
    "NAR " <> narPath name <> " hashes to " <> formatNixHash stored <> ", narinfo FileHash is " <> formatNixHash declared

-- | The request path, relative to the cache root, that serves a NAR.
narPath :: Text -> Text
narPath name = narRouteSegment <> "/" <> name

-- | What a narinfo upload came to once its NAR was checked.
data NarInfoWrite
  = NarInfoWritten
  | NarInfoRefused !NarRefusal
  | NarInfoNarUnreadable !IOException
  | NarInfoSignFailed !String
  | -- | The hash key failed 'sanitizePath'.
    NarInfoBadKey
  deriving (Eq, Show)

-- | Store a narinfo over the NAR it claims: check the stored NAR against
-- the claim ('judgeStoredNar'), sign the narinfo with @signer@ (as
-- 'signNarInfo' does), and write it under the hash key, all within one
-- hold of the store's gate ('withoutRemoval').  So no reclaim removes
-- the NAR between the check and the write: one that starts in between
-- waits for the write, and then finds the narinfo naming the NAR.
storeNarInfo :: FileStore -> (NarInfo -> IO (Either String ByteString)) -> Text -> NarInfo -> NarClaim -> IO NarInfoWrite
storeNarInfo store signer hashKey ni claim = withoutRemoval store $ do
  stored <- readStoredNar store (ncFileName claim)
  case judgeStoredNar claim <$> stored of
    Left err -> pure (NarInfoNarUnreadable err)
    Right (Left refusal) -> pure (NarInfoRefused refusal)
    Right (Right ()) -> do
      signedResult <- signer ni
      case signedResult of
        Left err -> pure (NarInfoSignFailed err)
        Right signed -> do
          ok <- writeNarInfo store hashKey signed
          pure (if ok then NarInfoWritten else NarInfoBadKey)

-- | Refuse a narinfo over the NAR it names (see 'narClaim' and
-- 'judgeStoredNar'): a 400 naming the problem.
refuseNar :: Request -> (Response -> IO ResponseReceived) -> NarRefusal -> IO ResponseReceived
refuseNar req respond refusal = do
  let msg = renderNarRefusal refusal
  logWarn req ("BADNAR: " <> T.unpack msg)
  respond (badRequest msg)

-- | Read a stored NAR through once in constant memory, for its size and
-- SHA-256; 'Nothing' when no file is stored under the name.  The name
-- resolves through 'narFilePath', as @GET \/nar\/\<file\>@ does.
--
-- An upload of the same name while this reads is renamed into place,
-- and on POSIX the open handle keeps reading the file it opened, so
-- the result describes one whole upload or the other, never a mix.
readStoredNar :: FileStore -> Text -> IO (Either IOException (Maybe StoredNar))
readStoredNar store fileName = try (traverse measure =<< narFilePath store fileName)
  where
    measure path = withBinaryFile path ReadMode (consume 0 hashInit)
    consume !size !ctx handle = do
      chunk <- BS.hGetSome handle storedNarReadBytes
      if BS.null chunk
        then pure StoredNar {snSize = size, snHash = hashFinalize ctx}
        else consume (size + fromIntegral (BS.length chunk)) (hashUpdate ctx chunk) handle

-- ---------------------------------------------------------------------------
-- Request body limiting
-- ---------------------------------------------------------------------------

-- | Read the request body, rejecting payloads over the given limit.
--
-- A declared @Content-Length@ over the limit is rejected up front; otherwise
-- (including unsized/chunked transfers) the body is read in bounded chunks with
-- a running size check that aborts before exceeding the limit, so memory stays
-- bounded regardless of the declared length.
readBodyLimited :: Int -> Request -> IO (Maybe ByteString)
readBodyLimited limit req = case requestBodyLength req of
  KnownLength len
    | len > fromIntegral limit -> pure Nothing
  _ -> readChunks [] 0
  where
    readChunks acc total = do
      chunk <- getRequestBodyChunk req
      if BS.null chunk
        then pure (Just (BS.concat (reverse acc)))
        else
          let newTotal = total + BS.length chunk
           in if newTotal > limit
                then pure Nothing
                else readChunks (chunk : acc) newTotal

-- | Run an action with the limited request body, responding 413 if too large.
withLimitedBody :: Int -> Request -> (Response -> IO ResponseReceived) -> (ByteString -> IO ResponseReceived) -> IO ResponseReceived
withLimitedBody limit req respond action = do
  bodyResult <- readBodyLimited limit req
  maybe (overLimit req respond) action bodyResult

-- ---------------------------------------------------------------------------
-- Auth
-- ---------------------------------------------------------------------------

-- | Gate a handler behind API key authentication.
--
-- If no key is configured, the action is permitted (open mode).
-- Otherwise the request must carry @Authorization: Bearer \<key\>@.
-- Uses constant-time comparison to prevent timing attacks.
requireAuth :: ServerConfig -> Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived -> IO ResponseReceived
requireAuth cfg req respond action = case scApiKey cfg of
  Nothing -> action
  Just expected ->
    let provided = lookup HTTP.hAuthorization (requestHeaders req)
        expectedHeader = "Bearer " <> expected
     in if maybe False (constEq expectedHeader) provided
          then action
          else do
            logWarn req "REJECTED"
            respond (responseLBS HTTP.status401 textHeaders "unauthorized")

-- ---------------------------------------------------------------------------
-- Signing
-- ---------------------------------------------------------------------------

-- | Sign a validated 't:NarInfo' if a signing key is configured.
--
-- With no key, returns the unsigned rendering (intentional - the operator
-- configured none).  With a key, FAILS CLOSED: a signing error returns 'Left'
-- so the handler refuses the write rather than persisting an unsigned narinfo
-- on a cache that is supposed to sign.
signNarInfo :: Maybe SecretKey -> NarInfo -> IO (Either String ByteString)
signNarInfo Nothing ni = pure (Right (renderNarInfoBytes ni))
signNarInfo (Just sk) ni = case sign sk ni of
  Left err -> do
    hPutStrLn stderr ("ERROR: signNarInfo: sign failed: " ++ err)
    pure (Left err)
  Right sig ->
    let signed = ni {niSigs = niSigs ni ++ [sig]}
     in pure (Right (renderNarInfoBytes signed))

-- | Render a 't:NarInfo' to its UTF-8 encoded wire format.
renderNarInfoBytes :: NarInfo -> ByteString
renderNarInfoBytes = TE.encodeUtf8 . renderNarInfo

-- ---------------------------------------------------------------------------
-- Logging
-- ---------------------------------------------------------------------------

-- | Log a server-side warning to stderr with request context.
logWarn :: Request -> String -> IO ()
logWarn req msg =
  hPutStrLn stderr $
    msg
      <> " "
      <> BS8.unpack (requestMethod req)
      <> " /"
      <> T.unpack (T.intercalate "/" (pathInfo req))

-- ---------------------------------------------------------------------------
-- Response helpers
-- ---------------------------------------------------------------------------

-- | Render the nix-cache-info response body.
renderCacheInfo :: FileStore -> ByteString
renderCacheInfo store =
  let info = getCacheInfo store
   in TE.encodeUtf8 $
        T.unlines
          [ "StoreDir: " <> ciStoreDir info,
            "WantMassQuery: " <> boolText (ciWantMassQuery info),
            "Priority: " <> T.pack (show (ciPriority info))
          ]

-- | Render a Bool as @1@ or @0@.
boolText :: Bool -> Text
boolText True = "1"
boolText False = "0"

-- | 404 Not Found response.
notFound :: Response
notFound = responseLBS HTTP.status404 textHeaders "not found"

-- | 400 Bad Request with a text error message.
badRequest :: Text -> Response
badRequest msg = responseLBS HTTP.status400 textHeaders (textBody msg)

-- | 200, the answer to every write that succeeds.
okResponse :: Response
okResponse = responseLBS HTTP.status200 textHeaders "ok"

-- | Refuse a request naming a file the store cannot hold.
badPath :: Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived
badPath req respond = do
  logWarn req "BADPATH"
  respond (badRequest "invalid path")

-- | Refuse a request body over its cap.
overLimit :: Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived
overLimit req respond = do
  logWarn req "OVERLIMIT"
  respond (responseLBS HTTP.status413 textHeaders "request body too large")

-- | Refuse a body whose declared @Content-Length@ is over the cap before
-- reading any of it, or run the action.
refuseDeclaredOver :: Int -> Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived -> IO ResponseReceived
refuseDeclaredOver limit req respond action = case requestBodyLength req of
  KnownLength len
    | len > fromIntegral limit -> overLimit req respond
  _ -> action

-- | Refuse a request naming no staged upload of the file: one never
-- begun, already completed, or reclaimed.
unknownUpload :: Request -> (Response -> IO ResponseReceived) -> Text -> Text -> IO ResponseReceived
unknownUpload req respond fileName rawId = do
  logWarn req "NOUPLOAD"
  respond (responseLBS HTTP.status404 textHeaders (textBody ("no upload " <> rawId <> " of " <> narPath fileName)))

-- | Refuse a well-formed request that disagrees with the upload as
-- stored, with 409: the client can resolve it (send the missing part,
-- declare what it sent) and try again.
refuseConflict :: Request -> (Response -> IO ResponseReceived) -> Text -> IO ResponseReceived
refuseConflict req respond msg = do
  logWarn req ("CONFLICT: " <> T.unpack msg)
  respond (responseLBS HTTP.status409 textHeaders (textBody msg))

-- | A value shown as text.
showText :: (Show a) => a -> Text
showText = T.pack . show

-- | A text response body.
textBody :: Text -> BL.ByteString
textBody = BL.fromStrict . TE.encodeUtf8

-- | A text response body of lines.
textLines :: [Text] -> BL.ByteString
textLines = textBody . T.unlines

-- | Map any uncaught handler exception to a generic 500, so internal error
-- detail (filesystem paths, exception text) is never leaked to clients.
onExceptionResponse :: e -> Response
onExceptionResponse _ = responseLBS HTTP.status500 textHeaders "internal server error"

-- | Content-Type: text/plain headers.
textHeaders :: HTTP.ResponseHeaders
textHeaders = [(HTTP.hContentType, "text/plain")]

htmlHeaders :: HTTP.ResponseHeaders
htmlHeaders = [(HTTP.hContentType, "text/html; charset=utf-8")]

-- | Headers for the authenticated answers that read across the store
-- (the hash listing, the reports on a reclaim and on expired entries):
-- they change with every upload, so intermediaries must never cache them.
uncachedHeaders :: HTTP.ResponseHeaders
uncachedHeaders =
  [ (HTTP.hContentType, "text/plain"),
    (HTTP.hCacheControl, "no-store")
  ]

-- | Content-Type and caching headers for a narinfo response.
-- A narinfo body is NOT immutable for a fixed key - re-uploading the same store
-- path to add or rotate a signature changes it - so it is cacheable but must
-- stay revalidatable (no @immutable@).
narInfoHeaders :: HTTP.ResponseHeaders
narInfoHeaders =
  [ (HTTP.hContentType, "text/x-nix-narinfo"),
    (HTTP.hCacheControl, "public, max-age=3600, must-revalidate")
  ]

-- | Content-Type: application/octet-stream headers.
-- NAR files are content-addressed (keyed by content hash) and immutable
-- once written, so they are safe to cache indefinitely at the CDN edge.
octetHeaders :: HTTP.ResponseHeaders
octetHeaders =
  [ (HTTP.hContentType, "application/octet-stream"),
    (HTTP.hCacheControl, "public, max-age=31536000, immutable")
  ]
