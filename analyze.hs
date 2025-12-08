{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

import Control.Exception (catch)
import Control.Monad (when)
import Data.Aeson
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.HashMap.Strict as HM
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import GHC.Generics (Generic)
import Network.HTTP.Client
import Network.HTTP.Client.TLS
import Network.HTTP.Types.Header (hAuthorization, hContentType)
import System.Environment (getEnv)
import System.FilePath ((</>))
import qualified Data.Vector as V

--------------------------------------------------------------------------------
-- data model

data Agent = Agent {name :: Text} deriving (Show, Generic)

instance FromJSON Agent

data ScoreboardTeam = ScoreboardTeam
  { teamId :: Text,
    roundsWon :: Int,
    roundsLost :: Int,
    won :: Bool
  }
  deriving (Show, Generic)

instance ToJSON ScoreboardTeam where
  toEncoding = genericToEncoding defaultOptions

data ScoreboardPlayer = ScoreboardPlayer
  { gameName :: Text,
    tagline :: Text,
    character :: Text,
    team :: Text,
    kills :: Text,
    deaths :: Text,
    assists :: Text,
    score :: Text
  }
  deriving (Show, Generic)

instance ToJSON ScoreboardPlayer where
  toEncoding = genericToEncoding defaultOptions

data Scoreboard = Scoreboard
  { timestamp :: Int,
    map :: Text,
    mode :: Text,
    teams :: [ScoreboardTeam],
    players :: [ScoreboardPlayer]
  }
  deriving (Show, Generic)

instance ToJSON Scoreboard where
  toEncoding = genericToEncoding defaultOptions

--------------------------------------------------------------------------------
-- HTTP

tlsManager :: IO Manager
tlsManager = newManager $ mkManagerSettings (TLSSettingsSimple True False False) Nothing

sendJSON :: Manager -> Request -> IO Value
sendJSON mgr req = do
  resp <- httpLbs req mgr
  let body = responseBody resp
  case eitherDecode body of
    Left err -> fail $ "JSON decode error: " <> err <> "\nBody: " <> BC.unpack (BL.toStrict body)
    Right v -> pure v

basicAuth :: String -> BS.ByteString
basicAuth password =
  "Basic " <> B64.encode (BC.pack ("riot:" <> password))

bearer :: Text -> BS.ByteString
bearer tok = "Bearer " <> TE.encodeUtf8 tok

--------------------------------------------------------------------------------
-- API call

readLockfile :: IO (String, String)
readLockfile = do
  local <- getEnv "LOCALAPPDATA"
  let path = local </> "Riot Games" </> "Riot Client" </> "Config" </> "lockfile"
  content <- readFile path
  let parts = wordsWhen (== ':') (trim content)
  when (length parts < 5) $ fail "Unexpected lockfile format"
  let port = parts !! 2
  let password = parts !! 3
  pure (port, password)

getAccessToken :: Manager -> String -> String -> IO Text
getAccessToken mgr port password = do
  initReq <- parseRequest $ "https://127.0.0.1:" <> port <> "/entitlements/v1/token"
  let req =
        initReq
          { method = "GET",
            requestHeaders =
              [ (hAuthorization, basicAuth password)
              ]
          }
  val <- sendJSON mgr req
  case parseMaybe (\o -> o .: "accessToken") val of
    Just tok -> pure tok
    Nothing -> fail "accessToken missing in response"

getEntitlements :: Manager -> Text -> IO Text
getEntitlements mgr accessToken = do
  initReq <- parseRequest "https://entitlements.auth.riotgames.com/api/token/v1"
  let req =
        initReq
          { method = "POST",
            requestBody = RequestBodyBS (BC.pack "{}"),
            requestHeaders =
              [ (hAuthorization, bearer accessToken),
                (hContentType, "application/json")
              ]
          }
  val <- sendJSON mgr req
  case parseMaybe (\o -> o .: "entitlements_token") val of
    Just tok -> pure tok
    Nothing -> fail "entitlements_token missing in response"

getPUUID :: Manager -> Text -> IO Text
getPUUID mgr accessToken = do
  initReq <- parseRequest "https://auth.riotgames.com/userinfo"
  let req = initReq {requestHeaders = [(hAuthorization, bearer accessToken)]}
  val <- sendJSON mgr req
  case parseMaybe (\o -> o .: "sub") val of
    Just puuid -> pure puuid
    Nothing -> fail "PUUID missing in response"

getRegion :: Manager -> Text -> Text -> IO Text
getRegion mgr accessToken entToken = do
  initReq <- parseRequest "https://riot-geo.pas.si.riotgames.com/pas/v1/product/valorant"
  let req =
        initReq
          { requestHeaders =
              [ (hAuthorization, bearer accessToken),
                ("X-Riot-Entitlements-JWT", TE.encodeUtf8 entToken)
              ]
          }
  val <- sendJSON mgr req
  case parseMaybe (\o -> (o .: "affinities") >>= (.: "live")) val of
    Just shard -> pure shard
    Nothing -> fail "Region (shard) missing in response"

commonHeaders :: Text -> Text -> [(HeaderName, BS.ByteString)]
commonHeaders accessToken entToken =
  [ (hAuthorization, bearer accessToken),
    ("X-Riot-Entitlements-JWT", TE.encodeUtf8 entToken),
    ("X-Riot-ClientVersion", "release-07.09-shipping"),
    ("X-Riot-ClientPlatform", clientPlatform)
  ]

clientPlatform :: BS.ByteString
clientPlatform =
  let raw =
        "{\"platformType\":\"PC\",\"platformOS\":\"Windows\",\"platformOSVersion\":\"10.0.0.0\",\"platformChipset\":\"Unknown\"}"
   in B64.encode (BC.pack raw)

getMatchHistory' :: Manager -> Text -> Text -> Text -> Text -> IO [Text]
getMatchHistory' mgr accessToken entToken shard puuid = do
  initReq <-
    parseRequest $
      "https://pd."
        <> T.unpack shard
        <> ".a.pvp.net/match-history/v1/history/"
        <> T.unpack puuid
        <> "?startIndex=0&endIndex=5"
  let req = initReq {requestHeaders = commonHeaders accessToken entToken}
  val <- sendJSON mgr req
  let parser :: Value -> Parser [Text]
      parser = withObject "historyRoot" $ \o ->
        o .: "History"
          >>= withArray "history" (fmap catMaybes . mapM matchIdFromValue . V.toList)
      matchIdFromValue = withObject "historyItem" $ \o -> o .:? "MatchID"
  case parseMaybe parser val of
    Just ids -> pure ids
    Nothing -> fail "History missing or malformed"

getCurrentMatchId :: Manager -> Text -> Text -> Text -> IO (Maybe Text)
getCurrentMatchId mgr accessToken entToken shard puuid = do
  initReq <-
    parseRequest $
      "https://glz-"
        <> T.unpack shard
        <> "-1."
        <> T.unpack shard
        <> ".a.pvp.net/core-game/v1/players/"
        <> T.unpack puuid
  let req = initReq {requestHeaders = commonHeaders accessToken entToken}
  (Just <$> (sendJSON mgr req >>= extract)) `catch` \(_ :: HttpException) -> pure Nothing
  where
    extract v =
      case parseMaybe (\o -> o .: "MatchID") v of
        Just mid -> pure mid
        Nothing -> fail "MatchID missing in active match response"

getMatchDetails :: Manager -> Text -> Text -> Text -> IO Value
getMatchDetails mgr accessToken entToken shard matchId = do
  initReq <-
    parseRequest $
      "https://pd."
        <> T.unpack shard
        <> ".a.pvp.net/match-details/v1/matches/"
        <> T.unpack matchId
  let req = initReq {requestHeaders = commonHeaders accessToken entToken}
  sendJSON mgr req

--------------------------------------------------------------------------------
-- parse

numOrDash :: Text -> Maybe Value -> Text
numOrDash key stats =
  case stats >>= lookupKey key of
    Just (Number n) -> T.pack (show (round n :: Int))
    _ -> "-"

lookupKey :: Text -> Value -> Maybe Value
lookupKey k (Object o) = HM.lookup k o
lookupKey _ _ = Nothing

parseScoreboard :: HM.HashMap Text Agent -> Value -> Either String Scoreboard
parseScoreboard agents = parseEither parser
  where
    parser :: Value -> Parser Scoreboard
    parser v = withObject "root" go v

    go o = do
      matchInfo <- o .: "matchInfo"
      timestamp <- matchInfo .: "gameStartMillis"
      mapId <- matchInfo .: "mapId"

      teamsArr <- o .: "teams"
      teams <-
        withArray "teams" (mapM parseTeam . V.toList) teamsArr

      playersArr <- o .: "players"
      players <-
        withArray "players" (fmap catMaybes . mapM parsePlayer . V.toList) playersArr

      pure
        Scoreboard
          { timestamp = timestamp,
            map = mapId,
            mode = "Custom",
            teams = teams,
            players = players
          }

    parseTeam = withObject "team" $ \t ->
      ScoreboardTeam
        <$> t .: "teamId"
        <*> t .: "roundsWon"
        <*> t .: "roundsLost"
        <*> t .:? "won" .!= False

    parsePlayer = withObject "player" $ \p -> do
      teamId <- p .: "teamId"
      if teamId == "Neutral"
        then pure Nothing
        else do
          charId <- p .: "characterId"
          let agentName = maybe charId name (HM.lookup charId agents)
          gameName <- p .: "gameName"
          tagline <- p .: "tagline"
          stats <- p .:? "stats"
          let mk field = numOrDash field stats
          pure $
            Just
              ScoreboardPlayer
                { gameName = gameName,
                  tagline = tagline,
                  character = agentName,
                  team = teamId,
                  kills = mk "kills",
                  deaths = mk "deaths",
                  assists = mk "assists",
                  score = mk "score"
                }

--------------------------------------------------------------------------------
-- util

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile (== '\n') . dropWhile (== '\r') . dropWhile (== ' ')

wordsWhen :: (Char -> Bool) -> String -> [String]
wordsWhen p s =
  case dropWhile p s of
    "" -> []
    s' ->
      w : wordsWhen p s''
      where
        (w, s'') = break p s'

--------------------------------------------------------------------------------
-- main

main :: IO ()
main = do
  mgr <- tlsManager
  agentsJson <- eitherDecodeFileStrict "agents_dict.json" :: IO (Either String (HM.HashMap Text Agent))
  agents <- case agentsJson of
    Left err -> fail $ "Failed to read agents_dict.json: " <> err
    Right a -> pure a

  putStrLn "[*] Reading lockfile..."
  (port, password) <- readLockfile
  putStrLn $ "[*] Port: " <> port

  putStrLn "[*] Fetching access token..."
  accessToken <- getAccessToken mgr port password

  putStrLn "[*] Fetching entitlements token..."
  entToken <- getEntitlements mgr accessToken

  putStrLn "[*] Fetching PUUID..."
  puuid <- getPUUID mgr accessToken
  TIO.putStrLn $ "[*] PUUID: " <> puuid

  putStrLn "[*] Resolving shard..."
  shard <-
    getRegion mgr accessToken entToken
      `catch` \(_ :: HttpException) -> do
        putStrLn "[!] Failed to fetch region, defaulting to ap"
        pure "ap"
  TIO.putStrLn $ "[*] Shard: " <> shard

  current <- getCurrentMatchId mgr accessToken entToken shard puuid
  case current of
    Just mid -> TIO.putStrLn $ "[*] Current match ID: " <> mid
    Nothing -> putStrLn "[!] No active match (expected if not in game)"

  putStrLn "[*] Fetching match history..."
  history <- getMatchHistory' mgr accessToken entToken shard puuid
  if null history
    then putStrLn "[!] No recent matches found"
    else do
      let latest = head history
      TIO.putStrLn $ "[*] Latest MatchID: " <> latest

      putStrLn "[*] Fetching match details..."
      details <- getMatchDetails mgr accessToken entToken shard latest

      case parseScoreboard agents details of
        Left err -> putStrLn $ "[!] Failed to parse scoreboard: " <> err
        Right sb -> do
          putStrLn "=== SCOREBOARD ==="
          BL8.putStrLn (encodePretty sb)
          putStrLn "=== ---------- ==="

-- aeson-pretty使わん
encodePretty :: ToJSON a => a -> BL.ByteString
encodePretty = encode
