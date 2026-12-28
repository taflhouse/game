{-# LANGUAGE LambdaCase #-}
module App.Route
  ( Route(..)
  , parseRoute
  , variantSlugMs
  , variantName
  , variantLabelFor
  , replayMoves
  , friendlyAuthError
  , friendlyProfileError
  , lookupVariant
    -- * URI helpers
  , homeURI
  , signInURI
  , signUpURI
  , configURI
  , playBoardURI
  , configureURI
  , playURI
  , gamePermalinkURI
  , profileURI
  , profileEditURI
  , joinURI
  , joinBareURI
  , loungeURI
  , yourGamesURI
  , playerURI
  , learnURI
  , learnLessonURI
  , tipsURI
  , tipURI
  , boardsURI
  , boardURI
  , historyURI
  , ladderURI
  , tournamentsURI
  , tournamentURI
  , tournamentCodeURI
  , createTournamentURI
  ) where

import Control.Monad (join)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Miso (URI(..), emptyURI)
import Miso.String (MisoString, ms, fromMisoString)

import Tafl.Board (MoveAction)
import Tafl.Rules (BoardVariant(..), variantSlug)
import Tafl.Game (act, GameState)

import Tafl.Lessons (TutorialLesson(..), lookupLesson)

data Route = HomeRoute | SignInRoute | SignUpRoute | ConfigRoute (Maybe BoardVariant) | ConfigureRoute (Maybe MisoString) | ProfileRoute | ProfileEditRoute
           | PlayRoute MisoString      -- /play/<uuid> active game
           | GameRoute MisoString      -- /games/<uuid> replay/permalink
           | JoinRoute (Maybe MisoString) -- /join or /join/<invite_code>
           | LoungeRoute               -- /lounge (redirects to home)
           | YourGamesRoute            -- /your-games past games list
           | PlayerRoute MisoString    -- /player/<username>
           | LearnRoute                -- /learn lesson select
           | LearnLessonRoute MisoString -- /learn/<lesson-id>
           | TipsRoute                 -- /learn/tips
           | TipRoute MisoString       -- /learn/tips/<tip-id>
           | BoardsRoute               -- /learn/boards
           | BoardRoute BoardVariant   -- /learn/boards/<variant>
           | HistoryRoute              -- /learn/history
           | LadderRoute               -- /ladder
           | TournamentsRoute          -- /tournaments list
           | TournamentRoute MisoString -- /tournaments/<uuid> detail
           | TournamentCodeRoute MisoString -- /tournaments/join/<code> private invite
           | CreateTournamentRoute     -- /tournaments/new

variantSlugMs :: BoardVariant -> MisoString
variantSlugMs v = ms (variantSlug v)

-- | The name to show for a board, given how it is stored.
variantLabelFor :: MisoString -> MisoString
variantLabelFor slug = maybe slug variantName (lookupVariant slug)

variantName :: BoardVariant -> MisoString
variantName = \case
  Brandubh      -> "Brandubh 7x7"
  Tablut        -> "Tablut 9x9"
  Classic       -> "Copenhagen 11x11"
  Line          -> "Line 11x11"
  Tawlbwrdd     -> "Tawlbwrdd 11x11"
  Lewis         -> "Lewis 11x11"
  Parlett       -> "Parlett 13x13"
  DamienWalker  -> "Damian Walker 15x15"
  AleaEvangelii -> "Alea Evangelii 19x19"

parseRoute :: URI -> Route
parseRoute uri = case uriPath uri of
  "lounge"   -> HomeRoute  -- lounge is now the home screen
  "your-games" -> YourGamesRoute
  "sign-in"  -> SignInRoute
  "sign-up"  -> SignUpRoute
  "new-game" -> ConfigRoute (join (Map.lookup "board" (uriQueryString uri)) >>= lookupVariant)
  "new-game/practice"    -> ConfigureRoute (Just "practice")
  "new-game/ai"          -> ConfigureRoute (Just "ai")
  "new-game/multiplayer" -> ConfigureRoute (Just "multiplayer")
  "new-game/configure"   -> ConfigureRoute Nothing
  "profile/edit" -> ProfileEditRoute
  "profile"  -> ProfileRoute
  "join"     -> JoinRoute Nothing
  "learn"    -> LearnRoute
  "learn/tips"   -> TipsRoute
  "learn/boards" -> BoardsRoute
  "learn/history" -> HistoryRoute
  "ladder"   -> LadderRoute
  "tournaments"     -> TournamentsRoute
  "tournaments/new" -> CreateTournamentRoute
  path
    | Just code <- msStripPrefix "tournaments/join/" path
    , not (null (fromMisoString code :: String)) -> TournamentCodeRoute code
    | Just tid <- msStripPrefix "tournaments/" path
    , isUUID tid -> TournamentRoute tid
    | Just uuid <- msStripPrefix "play/" path
    , isUUID uuid -> PlayRoute uuid
    | Just uuid <- msStripPrefix "games/" path
    , isUUID uuid -> GameRoute uuid
    | Just code <- msStripPrefix "join/" path
    , not (null (fromMisoString code :: String)) -> JoinRoute (Just code)
    | Just uname <- msStripPrefix "player/" path
    , not (null (fromMisoString uname :: String)) -> PlayerRoute uname
    | Just tid <- msStripPrefix "learn/tips/" path -> TipRoute tid
    | Just slug <- msStripPrefix "learn/boards/" path -> maybe BoardsRoute BoardRoute (lookupVariant slug)
    | Just rest <- msStripPrefix "learn/" path
    , not (null (fromMisoString rest :: String))
    -> case break' '/' (fromMisoString rest :: String) of
        (_, lid) | not (null lid) -> LearnLessonRoute (ms lid)
        (lid, _)                  -> LearnLessonRoute (ms lid)
    | otherwise   -> HomeRoute

msStripPrefix :: String -> MisoString -> Maybe MisoString
msStripPrefix pfx s =
  let str = fromMisoString s :: String
  in if pfx `isPrefixOf` str
     then Just (ms (drop (length pfx) str))
     else Nothing

-- | Split a string on the first occurrence of a character.
-- Returns (before, after) where 'after' does not include the delimiter.
-- If the character is not found, returns (input, "").
break' :: Char -> String -> (String, String)
break' c s = case break (== c) s of
  (a, [])    -> (a, [])
  (a, _:b)   -> (a, b)

isUUID :: MisoString -> Bool
isUUID s =
  let str = fromMisoString s :: String
  in length str == 36 && all (\c -> c `elem` ("0123456789abcdef-" :: [Char])) str

lookupVariant :: MisoString -> Maybe BoardVariant
lookupVariant slug = lookup slug [ (variantSlugMs v, v) | v <- [minBound .. maxBound] ]

-- | Replay a list of moves from an initial state, returning
--   (intermediateStates, finalState) so both mHistory and mGameState
--   can be populated in one pass.
replayMoves :: GameState -> [MoveAction] -> ([GameState], GameState)
replayMoves gs0 moves =
  let states = scanl act gs0 moves        -- gs0 : gs1 : ... : gsN
  in  (init states, last states)           -- history = all but last, final = last
  -- scanl always produces at least one element (gs0), so these are safe

friendlyAuthError :: MisoString -> MisoString
friendlyAuthError code = case (fromMisoString code :: String) of
  "email_not_confirmed" -> "Please check your email and confirm your account before signing in."
  "invalid_credentials" -> "Invalid email or password."
  "user_already_exists" -> "An account with this email already exists."
  "over_email_send_rate_limit" -> "Too many emails were requested. Try again later."
  "same_password" -> "You already use this password. Choose a different one."
  "weak_password" -> "Choose a password of at least 6 characters."
  _ -> "Something went wrong. Please try again."

-- | Map Postgres errors from saving a profile (unique / check constraints on
--   profiles.username) to something the user can act on.
friendlyProfileError :: MisoString -> MisoString
friendlyProfileError msg
  | "profiles_username_key" `isInfixOf` s = "That username is already taken."
  | "username_format" `isInfixOf` s =
      "Usernames must be 3-20 characters: letters, numbers, and underscores only."
  | otherwise = "Something went wrong. Please try again."
  where s = fromMisoString msg :: String

homeURI :: URI
homeURI = emptyURI

signInURI :: URI
signInURI = emptyURI { uriPath = "sign-in" }

signUpURI :: URI
signUpURI = emptyURI { uriPath = "sign-up" }

configURI :: URI
configURI = emptyURI { uriPath = "new-game" }

-- | The new game page with a board already chosen.
playBoardURI :: BoardVariant -> URI
playBoardURI v = configURI { uriQueryString = Map.singleton "board" (Just (variantSlugMs v)) }

configureURI :: MisoString -> URI
configureURI modeSlug = emptyURI { uriPath = "new-game/" <> modeSlug }

playURI :: MisoString -> URI
playURI uuid = emptyURI { uriPath = "play/" <> uuid }

gamePermalinkURI :: MisoString -> URI
gamePermalinkURI uuid = emptyURI { uriPath = "games/" <> uuid }

profileURI :: URI
profileURI = emptyURI { uriPath = "profile" }

profileEditURI :: URI
profileEditURI = emptyURI { uriPath = "profile/edit" }

joinURI :: MisoString -> URI
joinURI code = emptyURI { uriPath = "join/" <> code }

joinBareURI :: URI
joinBareURI = emptyURI { uriPath = "join" }

loungeURI :: URI
loungeURI = emptyURI { uriPath = "lounge" }

yourGamesURI :: URI
yourGamesURI = emptyURI { uriPath = "your-games" }

playerURI :: MisoString -> URI
playerURI uname = emptyURI { uriPath = "player/" <> uname }

learnURI :: URI
learnURI = emptyURI { uriPath = "learn" }

learnLessonURI :: MisoString -> URI
learnLessonURI lid = case lookupLesson (fromMisoString lid) of
  Just lesson -> emptyURI { uriPath = "learn/" <> ms (tlFolder lesson) <> "/" <> lid }
  Nothing     -> emptyURI { uriPath = "learn/" <> lid }

tipsURI :: URI
tipsURI = emptyURI { uriPath = "learn/tips" }

tipURI :: MisoString -> URI
tipURI tid = emptyURI { uriPath = "learn/tips/" <> tid }

boardsURI :: URI
boardsURI = emptyURI { uriPath = "learn/boards" }

boardURI :: BoardVariant -> URI
boardURI v = emptyURI { uriPath = "learn/boards/" <> variantSlugMs v }

historyURI :: URI
historyURI = emptyURI { uriPath = "learn/history" }

ladderURI :: URI
ladderURI = emptyURI { uriPath = "ladder" }

tournamentsURI :: URI
tournamentsURI = emptyURI { uriPath = "tournaments" }

tournamentURI :: MisoString -> URI
tournamentURI tid = emptyURI { uriPath = "tournaments/" <> tid }

tournamentCodeURI :: MisoString -> URI
tournamentCodeURI code = emptyURI { uriPath = "tournaments/join/" <> code }

createTournamentURI :: URI
createTournamentURI = emptyURI { uriPath = "tournaments/new" }
