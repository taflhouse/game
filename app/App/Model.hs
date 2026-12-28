module App.Model
  ( -- * Enums
    GameMode(..)
  , gameModeSlug
  , slugToGameMode
  , TimeControl(..)
  , InviteExpiry(..)
  , expirySeconds
  , Screen(..)
  , ViewMode(..)
  , DeferredMpAction(..)
    -- * Game init data
  , GameInitData(..)
  , gameInitUuid
    -- * Auth state
  , AuthState(..)
  , initAuthState
  , authEmail
  , authPassword
  , authError
  , authMessage
  , authLoading
    -- * Tip playback
  , TipDemo(..)
  , HeroDemo(..)
    -- * Model
  , Model(..)
  , initModel
  , mAuth
  , ladderSize
  , ladderOpen
  , profileTries
  , profileFailed
  ) where

import Miso.String (MisoString)
import Miso.Lens (Lens, lens)
import Supabase.Miso.Auth (Session)
import Supabase.Miso.Realtime (Channel)

import Tafl.Board (Side(..))
import Tafl.PastGames (GamesLoad, noLoad)
import Tafl.Rules (BoardVariant(..))

import App.JSON (Profile, GameRow(..), GameRecord, TournamentRow, TournamentPlayerRow, TournamentPairingRow)

-- ---------------------------------------------------------------------------
-- Enums
-- ---------------------------------------------------------------------------

data GameMode = PracticeMode | AiMode | MultiplayerMode
  deriving (Eq, Show)

gameModeSlug :: GameMode -> MisoString
gameModeSlug PracticeMode    = "practice"
gameModeSlug AiMode          = "ai"
gameModeSlug MultiplayerMode = "multiplayer"

slugToGameMode :: MisoString -> Maybe GameMode
slugToGameMode "practice"    = Just PracticeMode
slugToGameMode "ai"          = Just AiMode
slugToGameMode "multiplayer" = Just MultiplayerMode
slugToGameMode _             = Nothing

data TimeControl
  = NoTimeControl
  | BlitzControl !Int    -- total milliseconds per player
  | DailyControl !Int    -- seconds per move
  deriving (Eq, Show)

data InviteExpiry
  = Expiry10Min
  | Expiry1Hour
  | Expiry1Day
  | Expiry1Week
  deriving (Eq, Show)

expirySeconds :: InviteExpiry -> Int
expirySeconds Expiry10Min = 600
expirySeconds Expiry1Hour = 3600
expirySeconds Expiry1Day  = 86400
expirySeconds Expiry1Week = 604800

data Screen = HomeScreen | SignInScreen | SignUpScreen | ConfigScreen | ConfigureScreen | JoinScreen | GameScreen | ReplayScreen | ProfileScreen | ProfileEditScreen | LoadingScreen | LoungeScreen | YourGamesScreen | PlayerScreen | LearnScreen | TipsScreen | TipScreen MisoString | BoardsScreen | BoardScreen BoardVariant | HistoryScreen | LadderScreen | TournamentsScreen | TournamentScreen | CreateTournamentScreen
  deriving (Eq, Show)

data DeferredMpAction = DeferCreate | DeferJoin | DeferFindMatch | DeferToggleInterest
  deriving (Eq, Show)

data ViewMode = NormalView | ZenView
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Auth state
-- ---------------------------------------------------------------------------

data AuthState = AuthState
  { _authEmail    :: !MisoString
  , _authPassword :: !MisoString
  , _authError    :: Maybe MisoString
  , _authMessage  :: Maybe MisoString
  , _authLoading  :: !Bool
  } deriving (Eq)

initAuthState :: AuthState
initAuthState = AuthState "" "" Nothing Nothing False

authEmail, authPassword :: Lens AuthState MisoString
authEmail    = lens _authEmail    $ \r f -> r { _authEmail = f }
authPassword = lens _authPassword $ \r f -> r { _authPassword = f }

authError, authMessage :: Lens AuthState (Maybe MisoString)
authError   = lens _authError   $ \r f -> r { _authError = f }
authMessage = lens _authMessage $ \r f -> r { _authMessage = f }

authLoading :: Lens AuthState Bool
authLoading = lens _authLoading $ \r f -> r { _authLoading = f }

-- ---------------------------------------------------------------------------
-- Game init data (shared between root and game component)
-- ---------------------------------------------------------------------------

data GameInitData
  = NewLocalGame !MisoString !BoardVariant !GameMode !Side !Int !Int
    -- ^ uuid variant mode aiSide aiDepth aiNodeLimit
  | NewMultiplayerGame !BoardVariant !TimeControl !MisoString !MisoString !MisoString !MisoString !Bool !Bool !(Maybe Double) !(Maybe Double) !InviteExpiry
    -- ^ variant timeControl sidePreference invCode uuid qrDataUrl isRated isMatchmaking creatorRating creatorRd inviteExpiry
  | JoinGame !GameRow
    -- ^ joining via invite code (player not yet in the row)
  | ResumeGame !GameRow
    -- ^ resuming an existing game via /play/<uuid>
  deriving (Eq)

-- | Extract the UUID from any GameInitData variant.
gameInitUuid :: GameInitData -> MisoString
gameInitUuid (NewLocalGame uuid _ _ _ _ _)                  = uuid
gameInitUuid (NewMultiplayerGame _ _ _ _ uuid _ _ _ _ _ _)  = uuid
gameInitUuid (JoinGame gr)                                  = grwId gr
gameInitUuid (ResumeGame gr)                                = grwId gr

-- ---------------------------------------------------------------------------
-- Model
-- ---------------------------------------------------------------------------

-- | How far a tip's line has been played on its board.
data TipDemo = TipDemo
  { tdTip  :: !MisoString   -- ^ the tip shown part-way; every other tip is at its start
  , tdStep :: !Int          -- ^ moves played
  , tdRun  :: !Int          -- ^ goes up on every click, so a timer from an earlier one is ignored
  , tdPlaying :: !Bool
  } deriving Eq

-- | The game playing itself on the home page.
data HeroDemo = HeroDemo
  { hdStep    :: !Int    -- ^ moves played
  , hdPlaying :: !Bool
  , hdRun     :: !Int    -- ^ goes up on every start and stop, so an older timer is ignored
  } deriving Eq

data Model = Model
  { -- Navigation
    mScreen           :: !Screen
  , mGameMode         :: !GameMode
  , mVariant          :: !BoardVariant
  , mGameInitData     :: Maybe GameInitData
  , mReplayGameId     :: Maybe MisoString
    -- AI config (set in configure, passed to game via props)
  , mAiSide           :: !Side
  , mAiDepth          :: !Int
  , mAiNodeLimit      :: !Int
    -- Auth
  , mSession          :: Maybe Session
  , mSessionChecked   :: !Bool
  , _mAuth            :: !AuthState
    -- Profile
  , mProfile          :: Maybe Profile
  , mLinkExpired      :: !Bool  -- ^ The player came from an email link that no longer works
  , mPasswordReset    :: !Bool  -- ^ The player came from a password email, to choose a new one
  , mNeedsUsername    :: !Bool
  , mProfileFailures  :: !Int   -- ^ Failed tries at loading the profile, in a row
  , mProfileRetrying  :: !Bool  -- ^ The player pressed Retry
  , mUsernameInput    :: !MisoString
  , mEditUsername     :: !MisoString
  , mEditDisplayName  :: !MisoString
  , mProfileDropdown  :: !Bool
  , mNavMenuOpen      :: !Bool
    -- Home
  , mPastGames        :: [GameRecord]
  , mGamesLoading     :: !Bool
  , mGamesLoad        :: !(GamesLoad GameRecord)
  , mLocalGames       :: [GameRecord]
  , mShowQuoteRef     :: !Bool
  , mQuoteRefGen      :: !Int
    -- Multiplayer config
  , mIsRated          :: !Bool
  , mSidePreference   :: !MisoString
  , mTimeControl      :: !TimeControl
  , mInviteExpiry     :: !InviteExpiry
  , mJoinCodeInput    :: !MisoString
  , mHomeCodeInput    :: !MisoString     -- invite code typed into the home hero
  , mJoinNameInput    :: !MisoString
  , mJoinResolving    :: !Bool
  , mGuestName        :: Maybe MisoString
  , mDeferredMpAction :: Maybe DeferredMpAction
  , mPendingRatedJoin :: Maybe GameRow
  , mMatchInterested      :: !Bool
  , mMatchInterestChannel :: Maybe Channel
  , mMatchToast           :: Maybe GameRow
  , mMatchModal           :: Maybe GameRow
  , mMatchReadyStep       :: Maybe Int        -- Nothing=hidden, 0=explain, 1=filters
  , mMatchAny             :: !Bool
  , mMatchWantRated       :: !MisoString      -- "rated" / "casual" / "either"
  , mMatchWantTimed       :: !MisoString      -- "timed" / "untimed" / "either"
  , mMatchWantSide        :: !MisoString      -- "attacker" / "defender" / "either"
    -- View mode (used by replay; game component manages its own)
  , mViewMode         :: !ViewMode
  , mIsFullscreen     :: !Bool
  , mZenHint          :: !Bool
    -- UI chrome
  , mConfigExpanded   :: !Bool
  , mConfigModeChosen :: !Bool
  , mToast            :: Maybe MisoString
  , mShowDepthInfo    :: !Bool
  , mShowNodesInfo    :: !Bool
    -- Lounge
  , mLoungeOpen       :: [GameRow]
  , mLoungeLive       :: [GameRow]
  , mLoungeLoading    :: !Bool
  , mLoungeFilter     :: Maybe MisoString
    -- Rankings
  , mRankings         :: [Profile]
  , mRankingsLoading  :: !Bool
    -- Learn
  , mToday            :: !MisoString         -- ISO timestamp; "" until read. Decides which tips are out
  , mTipFilter        :: Maybe BoardVariant
  , mTipDemo          :: !TipDemo
  , mHeroDemo         :: !HeroDemo
    -- Player detail
  , mPlayerDetail     :: Maybe Profile
  , mPlayerGames      :: [GameRow]
  , mPlayerGamesLoading :: !Bool
    -- Tutorial
  , mTutorialLessonId :: Maybe MisoString
    -- Push notifications (app-level)
  , mPushStatus       :: !MisoString     -- "default" / "granted" / "denied" / "unsupported"
  , mPushPopover      :: !Bool
  , mPushBraveHelp    :: !Bool           -- popover shows Brave step-by-step
  , mIsBrave          :: !Bool
  , mIsFirefox        :: !Bool
  , mIsSafari         :: !Bool
  , mIsEdge           :: !Bool
  , mIsMacOS          :: !Bool
    -- Theme
  , mThemeMode        :: !MisoString     -- "light" / "dark" / "system"
  , mThemeTip         :: !Bool           -- pointing out the theme button
    -- Tournaments
  , mTournaments        :: [TournamentRow]
  , mTournamentsLoading :: !Bool
  , mTournament         :: Maybe TournamentRow
  , mTournamentPlayers  :: [TournamentPlayerRow]
  , mTournamentPairings :: [TournamentPairingRow]
  , mTournamentLoading  :: !Bool
  , mTournamentRound    :: !Int
  , mTFormName          :: !MisoString
  , mTFormDescription   :: !MisoString
  , mTFormFormat        :: !MisoString
  , mTFormVariant       :: !BoardVariant
  , mTFormTimeControl   :: !TimeControl
  , mTFormIsRated       :: !Bool
  , mTFormMaxPlayers    :: !MisoString
  , mTFormIsPrivate     :: !Bool
  , mTFormRoundInterval :: !Int
  , mTFormForfeitTimeout :: !Int
  , mTournamentCodeInput :: !MisoString
  , mTournamentConfirm  :: !(Maybe MisoString)  -- ^ "leave" / "cancel" awaiting a second click
  }

-- Manual Eq instance: skip mMatchInterestChannel (Channel wraps JSVal, no Eq)
instance Eq Model where
  a == b =
    mScreen a == mScreen b && mGameMode a == mGameMode b
    && mVariant a == mVariant b && mGameInitData a == mGameInitData b
    && mReplayGameId a == mReplayGameId b
    && mAiSide a == mAiSide b && mAiDepth a == mAiDepth b
    && mAiNodeLimit a == mAiNodeLimit b
    && mSession a == mSession b && mSessionChecked a == mSessionChecked b
    && _mAuth a == _mAuth b
    && mProfile a == mProfile b && mNeedsUsername a == mNeedsUsername b && mLinkExpired a == mLinkExpired b
    && mPasswordReset a == mPasswordReset b
    && mProfileFailures a == mProfileFailures b && mProfileRetrying a == mProfileRetrying b
    && mUsernameInput a == mUsernameInput b
    && mEditUsername a == mEditUsername b && mEditDisplayName a == mEditDisplayName b
    && mProfileDropdown a == mProfileDropdown b && mNavMenuOpen a == mNavMenuOpen b
    && mPastGames a == mPastGames b && mGamesLoading a == mGamesLoading b
    && mGamesLoad a == mGamesLoad b
    && mLocalGames a == mLocalGames b
    && mShowQuoteRef a == mShowQuoteRef b && mQuoteRefGen a == mQuoteRefGen b
    && mIsRated a == mIsRated b && mSidePreference a == mSidePreference b
    && mTimeControl a == mTimeControl b && mInviteExpiry a == mInviteExpiry b
    && mJoinCodeInput a == mJoinCodeInput b && mJoinNameInput a == mJoinNameInput b
    && mHomeCodeInput a == mHomeCodeInput b
    && mJoinResolving a == mJoinResolving b
    && mGuestName a == mGuestName b
    && mDeferredMpAction a == mDeferredMpAction b
    && mPendingRatedJoin a == mPendingRatedJoin b
    && mMatchInterested a == mMatchInterested b
    -- mMatchInterestChannel skipped (Channel has no Eq)
    && mMatchToast a == mMatchToast b && mMatchModal a == mMatchModal b
    && mMatchReadyStep a == mMatchReadyStep b
    && mMatchAny a == mMatchAny b
    && mMatchWantRated a == mMatchWantRated b
    && mMatchWantTimed a == mMatchWantTimed b
    && mMatchWantSide a == mMatchWantSide b
    && mViewMode a == mViewMode b && mIsFullscreen a == mIsFullscreen b
    && mZenHint a == mZenHint b
    && mConfigExpanded a == mConfigExpanded b
    && mConfigModeChosen a == mConfigModeChosen b
    && mToast a == mToast b
    && mShowDepthInfo a == mShowDepthInfo b && mShowNodesInfo a == mShowNodesInfo b
    && mLoungeOpen a == mLoungeOpen b && mLoungeLive a == mLoungeLive b
    && mLoungeLoading a == mLoungeLoading b && mLoungeFilter a == mLoungeFilter b
    && mRankings a == mRankings b
    && mRankingsLoading a == mRankingsLoading b
    && mToday a == mToday b && mTipFilter a == mTipFilter b
    && mTipDemo a == mTipDemo b && mHeroDemo a == mHeroDemo b
    && mPlayerDetail a == mPlayerDetail b && mPlayerGames a == mPlayerGames b
    && mPlayerGamesLoading a == mPlayerGamesLoading b
    && mTutorialLessonId a == mTutorialLessonId b
    && mPushStatus a == mPushStatus b
    && mPushPopover a == mPushPopover b
    && mPushBraveHelp a == mPushBraveHelp b
    && mIsBrave a == mIsBrave b
    && mIsFirefox a == mIsFirefox b
    && mIsSafari a == mIsSafari b
    && mIsEdge a == mIsEdge b
    && mIsMacOS a == mIsMacOS b
    && mThemeMode a == mThemeMode b
    && mThemeTip a == mThemeTip b
    && mTournaments a == mTournaments b
    && mTournamentsLoading a == mTournamentsLoading b
    && mTournament a == mTournament b
    && mTournamentPlayers a == mTournamentPlayers b
    && mTournamentPairings a == mTournamentPairings b
    && mTournamentLoading a == mTournamentLoading b
    && mTournamentRound a == mTournamentRound b
    && mTFormName a == mTFormName b
    && mTFormDescription a == mTFormDescription b
    && mTFormFormat a == mTFormFormat b
    && mTFormVariant a == mTFormVariant b
    && mTFormTimeControl a == mTFormTimeControl b
    && mTFormIsRated a == mTFormIsRated b
    && mTFormMaxPlayers a == mTFormMaxPlayers b
    && mTFormIsPrivate a == mTFormIsPrivate b
    && mTFormRoundInterval a == mTFormRoundInterval b
    && mTFormForfeitTimeout a == mTFormForfeitTimeout b
    && mTournamentCodeInput a == mTournamentCodeInput b
    && mTournamentConfirm a == mTournamentConfirm b

mAuth :: Lens Model AuthState
mAuth = lens _mAuth $ \r f -> r { _mAuth = f }

-- ---------------------------------------------------------------------------
-- Initial model
-- ---------------------------------------------------------------------------

initModel :: Model
initModel = Model
  { mScreen           = HomeScreen
  , mGameMode         = AiMode
  , mVariant          = Tablut
  , mGameInitData     = Nothing
  , mReplayGameId     = Nothing
  , mAiSide           = DefenderSide
  , mAiDepth          = 4
  , mAiNodeLimit      = 10000
  , mSession          = Nothing
  , mSessionChecked   = False
  , _mAuth            = initAuthState
  , mProfile          = Nothing
  , mLinkExpired      = False
  , mPasswordReset    = False
  , mNeedsUsername    = False
  , mProfileFailures  = 0
  , mProfileRetrying  = False
  , mUsernameInput    = ""
  , mEditUsername     = ""
  , mEditDisplayName  = ""
  , mProfileDropdown  = False
  , mNavMenuOpen      = False
  , mPastGames        = []
  , mGamesLoading     = False
  , mGamesLoad        = noLoad
  , mLocalGames       = []
  , mShowQuoteRef     = False
  , mQuoteRefGen      = 0
  , mIsRated          = True
  , mSidePreference   = "either"
  , mTimeControl      = NoTimeControl
  , mInviteExpiry     = Expiry10Min
  , mJoinCodeInput    = ""
  , mHomeCodeInput    = ""
  , mJoinNameInput    = ""
  , mJoinResolving    = False
  , mGuestName        = Nothing
  , mDeferredMpAction = Nothing
  , mPendingRatedJoin = Nothing
  , mMatchInterested      = False
  , mMatchInterestChannel = Nothing
  , mMatchToast           = Nothing
  , mMatchModal           = Nothing
  , mMatchReadyStep       = Nothing
  , mMatchAny             = True
  , mMatchWantRated       = "either"
  , mMatchWantTimed       = "either"
  , mMatchWantSide        = "either"
  , mViewMode         = NormalView
  , mIsFullscreen     = False
  , mZenHint          = False
  , mConfigExpanded   = False
  , mConfigModeChosen = False
  , mToast            = Nothing
  , mShowDepthInfo    = False
  , mShowNodesInfo    = False
  , mLoungeOpen       = []
  , mLoungeLive       = []
  , mLoungeLoading    = False
  , mLoungeFilter     = Nothing
  , mRankings         = []
  , mRankingsLoading  = False
  , mToday            = ""
  , mTipFilter        = Nothing
  , mTipDemo          = TipDemo "" 0 0 False
  , mHeroDemo         = HeroDemo 0 False 0
  , mPlayerDetail     = Nothing
  , mPlayerGames      = []
  , mPlayerGamesLoading = False
  , mTutorialLessonId = Nothing
  , mPushStatus       = "default"
  , mPushPopover      = False
  , mPushBraveHelp    = False
  , mIsBrave          = False
  , mIsFirefox        = False
  , mIsSafari         = False
  , mIsEdge           = False
  , mIsMacOS          = False
  , mThemeMode        = "light"
  , mThemeTip         = False
  , mTournaments        = []
  , mTournamentsLoading = False
  , mTournament         = Nothing
  , mTournamentPlayers  = []
  , mTournamentPairings = []
  , mTournamentLoading  = False
  , mTournamentRound    = 1
  , mTFormName          = ""
  , mTFormDescription   = ""
  , mTFormFormat        = "swiss"
  , mTFormVariant       = Tablut
  , mTFormTimeControl   = NoTimeControl
  , mTFormIsRated       = True
  , mTFormMaxPlayers    = ""
  , mTFormIsPrivate     = False
  , mTFormRoundInterval = 0
  , mTFormForfeitTimeout = 1440
  , mTournamentCodeInput = ""
  , mTournamentConfirm  = Nothing
  }

-- | How many rated players the ladder ranks, and how many there must be
-- before anything links to it.
ladderSize :: Int
ladderSize = 20

-- | How many times to try loading the profile before telling the player.
profileTries :: Int
profileTries = 2

-- | The signed-in player's profile could not be loaded.
profileFailed :: Model -> Bool
profileFailed m = mProfileFailures m >= profileTries && mProfile m == Nothing

-- | Whether enough players are rated to link to the ladder. False until the
-- rankings have loaded.
ladderOpen :: Model -> Bool
ladderOpen m = length (mRankings m) >= ladderSize
