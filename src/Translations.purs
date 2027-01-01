-- | The texts of the interface. There is a module for each language.
module Translations
  ( Translations
  ) where

-- | `locale` is the tag of the language itself.
type Translations =
  { locale :: String
  , language :: String
  , reconnecting :: String
  , signInAgain :: String
  , menu :: String
  , signIn :: String
  , signOut :: String
  , rememberMe :: String
  , testName :: String
  , sound :: String
  , saveSgf :: String
  , drawingSettings :: String
  , resign :: String
  , draw :: String
  , continueFromHere :: String
  , continueFromHereHint :: String
  , whoPlays :: String
  , twoPlayers :: String
  , aiPlaysFirst :: String
  , aiPlaysSecond :: String
  , ai :: String
  , you :: String
  , player1 :: String
  , player2 :: String
  , firstPosition :: String
  , previousMove :: String
  , shownMove :: String
  , nextMove :: String
  , latestMove :: String
  , newGame :: String
  , waitingForOpponent :: String
  , opponent :: String
  , online :: String
  , againstAI :: String
  , onOneDevice :: String
  , board :: String
  , width :: String
  , height :: String
  , opening :: String
  , cross :: String
  , tripleCross :: String
  , quadrupleCross :: String
  , time :: String
  , minutes :: String
  , minutesUnit :: String
  , seconds :: String
  , secondsUnit :: String
  , perMove :: String
  , timeControl :: String
  , increment :: String
  , incrementHint :: String
  , delay :: String
  , delayHint :: String
  , youPlay :: String
  , first :: String
  , second :: String
  , createGame :: String
  , cancelGame :: String
  , startGame :: String
  , signInToPlay :: String
  , outOfRange :: { name :: String, from :: Int, to :: Int } -> String
  , openingDoesNotFit :: String
  , timeTooShort :: String
  , chooseNickname :: String
  , nickname :: String
  , nicknameRules :: String
  , nicknameAvailable :: String
  , nicknameTaken :: String
  , nicknameChecking :: String
  , nicknameHint :: String
  , cancel :: String
  , continue :: String
  , expand :: String
  , collapse :: String
  , games :: String
  , openGames :: String
  , players :: String
  , aiGame :: String
  , localGame :: String
  , deletePrompt :: String
  , deleteLocalGame :: String
  , confirmDeleteLocalGame :: String
  , versus :: String
  , playPrompt :: String
  , playWith :: String -> String
  , confirmPlayWith :: String -> String
  , playsFirst :: String -> String
  , playsSecond :: String -> String
  , for :: String
  , forAnotherPlayer :: String
  , onlyPlayerCanJoin :: String -> String
  , onlyAnotherPlayerCanJoin :: String
  , ratingHint :: { rating :: String, deviation :: String, volatility :: String } -> String
  , player :: String
  , noSuchPlayer :: String
  , ratingSummary :: { rating :: Int, deviation :: Int } -> String
  , gamesCount :: Int -> String
  , gamesNotLoaded :: String
  , tryAgain :: String
  , loading :: String
  , noFinishedGames :: String
  , pages :: String
  , latestGames :: String
  , laterGames :: String
  , earlierGames :: String
  , earliestGames :: String
  , won :: String
  , lost :: String
  , drawn :: String
  , byResignation :: String
  , byGrounding :: String
  , onTime :: String
  , byAgreement :: String
  , appearance :: String
  , gridThickness :: String
  , pointRadius :: String
  , opacity :: String
  , options :: String
  , fullFill :: String
  , extendedFill :: String
  , innerSurroundings :: String
  , horizontalReflection :: String
  , verticalReflection :: String
  , colorsDark :: String
  , colorsLight :: String
  , grid :: String
  , firstPlayer :: String
  , secondPlayer :: String
  , swapColors :: String
  , coordinates :: String
  , top :: String
  , right :: String
  , bottom :: String
  , left :: String
  , updateSettings :: String
  , resetToDefault :: String
  }
