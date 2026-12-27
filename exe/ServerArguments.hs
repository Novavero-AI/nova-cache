-- | The command line of @nova-cache-server@.
module ServerArguments
  ( Arguments (..),
    parseArguments,
    usage,
  )
where

import Text.Read (readMaybe)

-- | The settings a command line names.  One it does not name comes from the
-- environment or is the default.
data Arguments = Arguments
  { argPort :: !(Maybe Int),
    argHost :: !(Maybe String),
    argStore :: !(Maybe FilePath),
    -- | The HTML file @GET \/@ serves.
    argRootPage :: !(Maybe FilePath),
    -- | Whether to run without a write key, with writes open to everyone.
    argAllowOpenWrites :: !Bool
  }
  deriving (Eq, Show)

-- | Read a command line, its flags in any order; the first of a repeated flag
-- counts.  Anything else in it is refused with the reason, so that a mistyped
-- command never starts a server.
parseArguments :: [String] -> Either String Arguments
parseArguments [] =
  Right
    Arguments
      { argPort = Nothing,
        argHost = Nothing,
        argStore = Nothing,
        argRootPage = Nothing,
        argAllowOpenWrites = False
      }
parseArguments (flag : rest)
  | flag == "--allow-open-writes" = (\given -> given {argAllowOpenWrites = True}) <$> parseArguments rest
  | Just setTo <- lookup flag valueFlags = case rest of
      [] -> Left (flag ++ " needs a value")
      value : others -> parseArguments others >>= setTo value
  | otherwise = Left ("unknown argument: " ++ flag)

-- | Each flag that takes a value, with what the value sets.
valueFlags :: [(String, String -> Arguments -> Either String Arguments)]
valueFlags =
  [ ("--port", \value given -> (\port -> given {argPort = Just port}) <$> portNumber value),
    ("--host", \value given -> Right given {argHost = Just value}),
    ("--store", \value given -> Right given {argStore = Just value}),
    ("--root-page", \value given -> Right given {argRootPage = Just value})
  ]

portNumber :: String -> Either String Int
portNumber value = maybe (Left ("the port is not a number: " ++ value)) Right (readMaybe value)

-- | How to call the server, in one line.
usage :: String
usage = "usage: nova-cache-server [--port PORT] [--host HOST] [--store DIR] [--root-page FILE] [--allow-open-writes]"
