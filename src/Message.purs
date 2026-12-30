module Message where

import Prelude

import Data.Argonaut (class DecodeJson, class EncodeJson, Json, JsonDecodeError(..), caseJsonObject, decodeJson, encodeJson, jsonEmptyObject, (.:), (.:?), (:=), (:=?), (~>), (~>?))
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Maybe as Maybe
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Show.Generic (genericShow)
import Data.Traversable (traverse)
import Data.Tuple (Tuple)
import Foreign.Object as Object
import Player as Player

newtype JsonInstant = JsonInstant Instant

derive instance Newtype JsonInstant _

derive newtype instance Eq JsonInstant

derive newtype instance Show JsonInstant

instance DecodeJson JsonInstant where
  decodeJson json = decodeJson json >>= (map wrap <<< Maybe.maybe (Left $ UnexpectedValue json) pure <<< Instant.instant <<< wrap)

newtype StringMap a = StringMap (Map String a)

instance DecodeJson a => DecodeJson (StringMap a) where
  decodeJson json =
    caseJsonObject (Left $ UnexpectedValue json)
      ( \obj ->
          map StringMap $ traverse decodeJson (Map.fromFoldable (Object.toUnfoldable obj :: Array (Tuple String Json)))
      )
      json

unwrapStringMap :: forall a. StringMap a -> Map String a
unwrapStringMap (StringMap map) = map

newtype Color = Color Player.Player

derive instance Newtype Color _

instance EncodeJson Color where
  encodeJson (Color Player.Red) = encodeJson "Red"
  encodeJson (Color Player.Black) = encodeJson "Black"

instance DecodeJson Color where
  decodeJson json = decodeJson json >>= case _ of
    "Red" -> pure $ wrap Player.Red
    "Black" -> pure $ wrap Player.Black
    other -> Left $ UnexpectedValue $ encodeJson other

derive instance Generic Color _

derive instance Eq Color

instance Show Color where
  show = genericShow

type GameId = String

type PlayerId = String

type FieldSize = { width :: Int, height :: Int }

data TimeControl
  -- | The increment is added to the clock after each move.
  = Fischer
  -- | The clock starts running only after the increment has passed since the
  -- | previous move. What is not used is lost.
  | Delay

derive instance Generic TimeControl _

derive instance Eq TimeControl

instance Show TimeControl where
  show = genericShow

instance EncodeJson TimeControl where
  encodeJson Fischer = encodeJson "Fischer"
  encodeJson Delay = encodeJson "Delay"

instance DecodeJson TimeControl where
  decodeJson json = decodeJson json >>= case _ of
    "Fischer" -> Right Fischer
    "Delay" -> Right Delay
    other -> Left $ UnexpectedValue $ encodeJson other

type GameTime = { total :: Int, increment :: Int, control :: TimeControl }

-- | The delay is what is left of it for the player to move.
type TimeLeft = { red :: Int, black :: Int, delay :: Int }

data Opening
  = Cross
  | TripleCross
  | QuadrupleCross
  -- | A position given by the creator of the game.
  | Custom

derive instance Generic Opening _

derive instance Eq Opening

instance Show Opening where
  show = genericShow

instance EncodeJson Opening where
  encodeJson Cross = encodeJson "Cross"
  encodeJson TripleCross = encodeJson "TripleCross"
  encodeJson QuadrupleCross = encodeJson "QuadrupleCross"
  encodeJson Custom = encodeJson "Custom"

instance DecodeJson Opening where
  decodeJson json = decodeJson json >>= case _ of
    "Cross" -> Right Cross
    "TripleCross" -> Right TripleCross
    "QuadrupleCross" -> Right QuadrupleCross
    "Custom" -> Right Custom
    other -> Left $ UnexpectedValue $ encodeJson other

type GameConfig = { size :: FieldSize, time :: GameTime, opening :: Opening }

type Coordinate = { x :: Int, y :: Int }

type Move = { coordinate :: Coordinate, player :: Color }

type Player = { nickname :: String, rating :: Number, deviation :: Number, volatility :: Number, bot :: Boolean }

-- | The nickname to show, with a mark if it's a bot.
displayName :: Player -> String
displayName player = if player.bot then "🤖 " <> player.nickname else player.nickname

-- | Only the player with `opponentId` can join the game if it's set. The color
-- | is the one of the player who created the game.
type OpenGame = { playerId :: PlayerId, player :: Player, config :: GameConfig, opponentId :: Maybe PlayerId, color :: Color }

type Game = { redPlayerId :: PlayerId, blackPlayerId :: PlayerId, redPlayer :: Player, blackPlayer :: Player, config :: GameConfig }

type Players = Map PlayerId Player
type OpenGames = Map GameId OpenGame
type Games = Map GameId Game

data DrawReason = AgreementDrawReason | GroundedDrawReason

derive instance Generic DrawReason _

derive instance Eq DrawReason

instance DecodeJson DrawReason where
  decodeJson json = decodeJson json >>= case _ of
    "Agreement" -> Right AgreementDrawReason
    "Grounded" -> Right GroundedDrawReason
    other -> Left $ UnexpectedValue $ encodeJson other

instance Show DrawReason where
  show = genericShow

data WinReason = ResignedWinReason | GroundedWinReason | TimeOutWinReason

derive instance Generic WinReason _

derive instance Eq WinReason

instance DecodeJson WinReason where
  decodeJson json = decodeJson json >>= case _ of
    "Resigned" -> Right ResignedWinReason
    "Grounded" -> Right GroundedWinReason
    "TimeOut" -> Right TimeOutWinReason
    other -> Left $ UnexpectedValue $ encodeJson other

instance Show WinReason where
  show = genericShow

data GameResult
  = WinGameResult Color WinReason
  | DrawGameResult DrawReason

instance DecodeJson GameResult where
  decodeJson json = do
    obj <- decodeJson json
    t <- obj .: "type"
    case t of
      "Win" -> WinGameResult <$> obj .: "winner" <*> obj .: "reason"
      "Draw" -> DrawGameResult <$> obj .: "reason"
      other -> Left $ UnexpectedValue $ encodeJson other

derive instance Generic GameResult _

derive instance Eq GameResult

instance Show GameResult where
  show = genericShow

winner :: GameResult -> Maybe Player.Player
winner = case _ of
  WinGameResult color _ -> Maybe.Just $ unwrap color
  DrawGameResult _ -> Maybe.Nothing

-- | A finished game.
type PlayedGame = { gameId :: GameId, game :: Game, startTime :: JsonInstant, result :: GameResult }

-- | A player with a page of their finished games.
type Profile =
  { playerId :: PlayerId
  -- | Starts from 0, which has the latest games.
  , page :: Int
  -- | There is nothing if the player doesn't exist.
  , player :: Maybe Player
  -- | How many games there are on all pages.
  , gamesCount :: Int
  , pagesCount :: Int
  , games :: Array PlayedGame
  }

data Request
  = GetAuthUrlRequest Boolean
  | AuthRequest String String String
  | AuthTestRequest String
  | SignOutRequest
  | CreateRequest GameConfig Color
  | CloseRequest GameId
  | JoinRequest GameId
  | SubscribeRequest GameId
  | UnsubscribeRequest GameId
  | PutPointRequest GameId Coordinate
  | ResignRequest GameId
  | DrawRequest GameId
  -- | The nickname and the registration from the response that asked for it.
  | ChooseNicknameRequest String (Maybe String)
  | CheckNicknameRequest String
  -- | The player and the page of their games.
  | GetProfileRequest PlayerId Int

derive instance Generic Request _

derive instance Eq Request

instance Show Request where
  show = genericShow

instance EncodeJson Request where
  encodeJson (GetAuthUrlRequest rememberMe) = "command" := "GetAuthUrl" ~> "rememberMe" := rememberMe ~> jsonEmptyObject
  encodeJson (AuthRequest code state authCookie) = "command" := "Auth" ~> "code" := code ~> "state" := state ~> "authCookie" := authCookie ~> jsonEmptyObject
  encodeJson (AuthTestRequest name) = "command" := "AuthTest" ~> "name" := name ~> jsonEmptyObject
  encodeJson SignOutRequest = "command" := "SignOut" ~> jsonEmptyObject
  encodeJson (CreateRequest config color) = "command" := "Create" ~> "config" := config ~> "color" := color ~> jsonEmptyObject
  encodeJson (CloseRequest gameId) = "command" := "Close" ~> "gameId" := gameId ~> jsonEmptyObject
  encodeJson (JoinRequest gameId) = "command" := "Join" ~> "gameId" := gameId ~> jsonEmptyObject
  encodeJson (SubscribeRequest gameId) = "command" := "Subscribe" ~> "gameId" := gameId ~> jsonEmptyObject
  encodeJson (UnsubscribeRequest gameId) = "command" := "Unsubscribe" ~> "gameId" := gameId ~> jsonEmptyObject
  encodeJson (PutPointRequest gameId coordinate) = "command" := "PutPoint" ~> "gameId" := gameId ~> "coordinate" := coordinate ~> jsonEmptyObject
  encodeJson (ResignRequest gameId) = "command" := "Resign" ~> "gameId" := gameId ~> jsonEmptyObject
  encodeJson (DrawRequest gameId) = "command" := "Draw" ~> "gameId" := gameId ~> jsonEmptyObject
  encodeJson (ChooseNicknameRequest nickname registration) = "command" := "ChooseNickname" ~> "nickname" := nickname ~> "registration" :=? registration ~>? jsonEmptyObject
  encodeJson (CheckNicknameRequest nickname) = "command" := "CheckNickname" ~> "nickname" := nickname ~> jsonEmptyObject
  encodeJson (GetProfileRequest playerId page) = "command" := "GetProfile" ~> "playerId" := playerId ~> "page" := page ~> jsonEmptyObject

data Response
  = InitResponse (Maybe PlayerId) (Map PlayerId Player) (Map GameId OpenGame) (Map GameId Game)
  -- | Sent regularly to tell a lost connection from a quiet one.
  | PingResponse
  | GameInitResponse GameId Game (Array Move) Instant (Maybe Color) TimeLeft (Maybe GameResult)
  | AuthUrlResponse String String
  | AuthResponse PlayerId String
  -- | The player has to choose a nickname. There is a registration if the player
  -- | isn't signed in until then.
  | ChooseNicknameResponse { registration :: Maybe String, suggestion :: Maybe String }
  | RegistrationExpiredResponse
  | PlayerJoinedResponse PlayerId Player
  | PlayerLeftResponse PlayerId
  | CreateResponse GameId OpenGame
  | CloseResponse GameId
  | StartResponse GameId Game
  | PutPointResponse GameId Move Instant TimeLeft
  | DrawResponse GameId Color Boolean
  | GameResultResponse GameId TimeLeft GameResult
  | NicknameChangedResponse PlayerId Player
  | NicknameAvailableResponse String Boolean
  | RatingsUpdatedResponse GameId PlayerId Player PlayerId Player
  | ProfileResponse Profile

derive instance Generic Response _

derive instance Eq Response

instance Show Response where
  show = genericShow

instance DecodeJson Response where
  decodeJson json = do
    let
      un :: JsonInstant -> Instant
      un = unwrap
    obj <- decodeJson json
    command <- obj .: "command"
    case command of
      "Init" -> InitResponse
        <$> obj .:? "playerId"
        <*> (map unwrapStringMap $ obj .: "players")
        <*> (map unwrapStringMap $ obj .: "openGames")
        <*> (map unwrapStringMap $ obj .: "games")
      "Ping" -> pure PingResponse
      "GameInit" -> GameInitResponse
        <$> obj .: "gameId"
        <*> obj .: "game"
        <*> obj .: "moves"
        <*> (map un $ obj .: "initTime")
        <*> obj .:? "drawOffer"
        <*> obj .: "timeLeft"
        <*> obj .: "result"
      "AuthUrl" -> AuthUrlResponse <$> obj .: "url" <*> obj .: "authCookie"
      "Auth" -> AuthResponse <$> obj .: "playerId" <*> obj .: "cookie"
      "ChooseNickname" -> ChooseNicknameResponse <$> ({ registration: _, suggestion: _ } <$> obj .:? "registration" <*> obj .:? "suggestion")
      "RegistrationExpired" -> pure RegistrationExpiredResponse
      "PlayerJoined" -> PlayerJoinedResponse <$> obj .: "playerId" <*> obj .: "player"
      "PlayerLeft" -> PlayerLeftResponse <$> obj .: "playerId"
      "Create" -> CreateResponse <$> obj .: "gameId" <*> obj .: "openGame"
      "Close" -> CloseResponse <$> obj .: "gameId"
      "Start" -> StartResponse <$> obj .: "gameId" <*> obj .: "game"
      "PutPoint" -> PutPointResponse <$> obj .: "gameId" <*> obj .: "move" <*> (map un $ obj .: "puttingTime") <*> obj .: "timeLeft"
      "Draw" -> DrawResponse <$> obj .: "gameId" <*> obj .: "player" <*> obj .: "offer"
      "GameResult" -> GameResultResponse <$> obj .: "gameId" <*> obj .: "timeLeft" <*> obj .: "result"
      "NicknameChanged" -> NicknameChangedResponse <$> obj .: "playerId" <*> obj .: "player"
      "NicknameAvailable" -> NicknameAvailableResponse <$> obj .: "nickname" <*> obj .: "available"
      "RatingsUpdated" -> RatingsUpdatedResponse <$> obj .: "gameId" <*> obj .: "redPlayerId" <*> obj .: "redPlayer" <*> obj .: "blackPlayerId" <*> obj .: "blackPlayer"
      "Profile" -> ProfileResponse <$> decodeJson json
      other -> Left $ UnexpectedValue $ encodeJson other
