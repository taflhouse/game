{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
module Tafl.Rules
  ( -- * Rules
    RuleSet(..)
    -- * Default rule sets
  , copenhagen
    -- * Board variants
  , BoardVariant(..)
  , variantDefaultRules
  , currentRulesVersion
  , rulesFor
  , variantSlug
  , slugToVariant
  ) where

import Data.Text (Text)
import Tafl.Board (Side(..))

-- | All configurable rules for a tafl variant.
data RuleSet = RuleSet
  { kingIsArmed            :: !Bool
  , kingCanReturnToCenter  :: !Bool
  , soldiersCrossThrone    :: !Bool   -- ^ soldiers may pass over the empty throne
  , attackerCountToCapture :: !Int    -- ^ 4, or 2 for a king who falls like a soldier away from the throne
  , repetitionTurnLimit    :: !Int
  , repetitionLoser        :: !(Maybe Side)
    -- ^ who loses when a position keeps returning. Nothing means a draw, and
    -- then turned and mirrored positions count as the same.
  , shieldWalls            :: !Bool
  , shieldWallsFromFront   :: !Bool   -- ^ a shield wall may also be closed from in front
  , shieldWallsPastKing    :: !Bool   -- ^ a row with the king in it still loses its other pieces
  , exitForts              :: !Bool
  , exitFortRequiresMobileKing :: !Bool
  , edgeEscape             :: !Bool   -- ^ the king escapes at any edge square
  , cornerBaseWidth        :: !Int    -- ^ 0 when the corners are ordinary squares
  , startingSide           :: !Side
  , saveBoardHistory       :: !Bool
  , saveActions            :: !Bool
  , skipExpensiveChecks    :: !Bool
  } deriving (Eq, Show)

-- | Copenhagen rules, as published at aagenielsen.dk/copenhagen_rules.php.
copenhagen :: RuleSet
copenhagen = RuleSet
  { kingIsArmed            = True
  , kingCanReturnToCenter  = True
  , soldiersCrossThrone    = True
  , attackerCountToCapture = 4
  , repetitionTurnLimit    = 3
  , repetitionLoser        = Just DefenderSide
  , shieldWalls            = True
  , shieldWallsFromFront   = False
  , shieldWallsPastKing    = True
  , exitFortRequiresMobileKing = True
  , exitForts              = True
  , edgeEscape             = False
  , cornerBaseWidth        = 1
  , startingSide           = AttackerSide
  , saveBoardHistory       = True
  , saveActions            = True
  , skipExpensiveChecks    = False
  }

-- | All available board variants.
data BoardVariant
  = Brandubh          -- ^ 7x7 Irish
  | Tablut            -- ^ 9x9 Saami
  | Classic           -- ^ 11x11 Copenhagen
  | Line              -- ^ 11x11 Linear formation
  | Tawlbwrdd         -- ^ 11x11 Welsh
  | Lewis             -- ^ 11x11 Lewis variant
  | Parlett           -- ^ 13x13 David Parlett variant
  | DamienWalker      -- ^ 15x15 Damien Walker variant
  | AleaEvangelii     -- ^ 19x19 Historical manuscript
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The version of the rules that new games are played under. Every game row
-- records its version, since a game is rebuilt by replaying its moves. A change
-- to any rule needs a new version here, with the old one kept in 'rulesFor'.
currentRulesVersion :: Int
currentRulesVersion = 2

-- | Rules for a given variant, for new games.
variantDefaultRules :: BoardVariant -> RuleSet
variantDefaultRules = rulesFor currentRulesVersion

-- | Rules for a given version and variant.
rulesFor :: Int -> BoardVariant -> RuleSet
rulesFor version variant
  | version <= 1 = version1 variant
  | otherwise    = case variant of
      -- No rules for Brandubh survive, and Linnaeus left a few gaps in Tablut.
      -- Both follow the historical rules at aagenielsen.dk/tablut_rules.php.
      Brandubh      -> historical
      Tablut        -> historical { edgeEscape = True, cornerBaseWidth = 0 }
      AleaEvangelii -> copenhagen { cornerBaseWidth = 2 }
      _             -> copenhagen
  where
    historical = copenhagen
      { attackerCountToCapture = 2, shieldWalls = False, exitForts = False }

-- | The rules of games made before versions were recorded.
version1 :: BoardVariant -> RuleSet
version1 variant = case variant of
  AleaEvangelii -> house { cornerBaseWidth = 2 }
  Brandubh      -> house { exitFortRequiresMobileKing = False }
  Tablut        -> house { exitFortRequiresMobileKing = False }
  _             -> house
  where
    house = copenhagen
      { soldiersCrossThrone = False, repetitionLoser = Nothing, shieldWallsFromFront = True
      , shieldWallsPastKing = False }

-- | URL-safe slug for a variant.
variantSlug :: BoardVariant -> Text
variantSlug = \case
  Brandubh      -> "brandubh"
  Tablut        -> "tablut"
  Classic       -> "copenhagen"
  Line          -> "line"
  Tawlbwrdd     -> "tawlbwrdd"
  Lewis         -> "lewis"
  Parlett       -> "parlett"
  DamienWalker  -> "damien-walker"
  AleaEvangelii -> "alea-evangelii"

-- | Look up a variant by its slug.
slugToVariant :: Text -> Maybe BoardVariant
slugToVariant = \case
  "brandubh"       -> Just Brandubh
  "tablut"         -> Just Tablut
  "copenhagen"     -> Just Classic
  "line"           -> Just Line
  "tawlbwrdd"      -> Just Tawlbwrdd
  "lewis"          -> Just Lewis
  "parlett"        -> Just Parlett
  "damien-walker"  -> Just DamienWalker
  "alea-evangelii" -> Just AleaEvangelii
  _                -> Nothing
