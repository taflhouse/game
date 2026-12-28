module App.Action (Action(..)) where

import Miso (URI)
import Miso.String (MisoString)
import Miso.JSON (Value)
import Supabase.Miso.Auth (AuthResponse, Session, SignUpEmail)
import Supabase.Miso.Realtime (Channel)

import Tafl.Board (Side)
import Tafl.Rules (BoardVariant)

import App.Model (GameMode, TimeControl, InviteExpiry)
import App.JSON (GameRecord, GameRow, TournamentRow)

data Action
  = NoOp
  -- Navigation
  | StartGame
  | StartGameWithId MisoString
  | GotoHome
  | GotoSignIn
  | GotoSignUp
  | GotoConfig
  | GotoJoin
  | GotoLearn
  | GotoLesson MisoString
  | GotoTips
  | GotoTip MisoString
  | GotoBoards
  | GotoBoard BoardVariant
  | GotoHistory
  | GotoLadder
  | SetTipFilter (Maybe BoardVariant)
  | SetToday MisoString
  -- Tip playback
  | PlayTip MisoString Int        -- tip, moves in its line
  | PauseTip
  | RestartTip MisoString Int     -- tip, moves in its line
  | ShowTipStep MisoString Int    -- tip, moves played
  | AdvanceTip Int Int            -- run, moves in the line
  -- The game on the home page
  | PlayHero Bool                 -- play or pause
  | RestartHero
  | AdvanceHero Int               -- run
  | ToggleConfigExpand
  | HandleURI URI
  -- Game config
  | SetGameMode GameMode
  | SetVariant BoardVariant
  | SetAiSide Side
  | SetAiDepth Int
  | SetAiNodeLimit Int
  -- Auth
  | SetAuthEmail MisoString
  | SetAuthPassword MisoString
  | DoSignUp
  | DoSignUpWith SignUpEmail
  | DoSignIn
  | ForgotPassword
  | ForgotPasswordSent Value
  | ForgotPasswordError MisoString
  | DoSignOut
  | AuthSuccess AuthResponse
  | AuthError MisoString
  | AnonAuthSuccess AuthResponse
  | AnonAuthError MisoString
  | SignOutSuccess Value
  | CheckSession
  | LinkExpired MisoString
  | PasswordResetOpened
  | SubmitNewPassword
  | NewPasswordSaved Value
  | KeepOldPassword
  | DoResendLink
  | DoResendLinkWith Value
  | ResendLinkSent Value
  | ValidateSession Session
  | SessionRestored (Maybe Session)
  | SessionNamed (Maybe Session) MisoString -- with the name a guest last used
  -- Home
  | GamesLoaded Int Value         -- run
  | GamesLoadError Int            -- run
  | ReloadPastGames
  | ChooseTheme MisoString
  | SetThemeMode MisoString Bool   -- ^ stored mode, and whether to show the tip
  | DismissThemeTip
  | ToggleQuoteRef
  | DismissQuoteRef
  | DismissQuoteRefTimed Int
  | LocalGamesLoaded [GameRecord]
  | DoMigrateGames MisoString [GameRecord]
  -- Toast
  | ShowToast MisoString
  | DismissToast
  -- Config UI
  | ToggleDepthInfo
  | ToggleNodesInfo
  -- Profile
  | SetUsernameInput MisoString
  | SubmitUsername
  | ProfileCreated Value
  | ProfileCreateError MisoString
  | ProfileLoaded Value
  | ProfileLoadError MisoString
  | LoadProfileAgain
  | RetryProfile
  | ToggleProfileDropdown
  | ToggleNavMenu
  | GotoProfile
  | GotoProfileEdit
  | GotoYourGames
  | SetEditUsername MisoString
  | SetEditDisplayName MisoString
  | SubmitProfileEdit
  | ProfileUpdated Value
  | ProfileUpdateError MisoString
  -- Multiplayer setup
  | CreateMultiplayerGame
  | InitMultiplayerGame MisoString MisoString MisoString  -- invCode uuid qrDataUrl
  | JoinMultiplayerGame
  | JoinCodeResolved Value
  | JoinCodeResolveFailed
  | GameFoundToJoin Value
  | GameJoinError MisoString
  | InviteCodeLookup Value
  | ResumeGameLoaded Value
  | ResumeGameLoadError MisoString
  | SetJoinCodeInput MisoString
  | SetJoinNameInput MisoString
  | SetSidePreference MisoString
  | SetTimeControl TimeControl
  | SetRated Bool
  | SetInviteExpiry InviteExpiry
  | JoinRatedAsGuest
  | JoinRatedWithSignIn
  -- Matchmaking
  | FindMatch
  | InitMatchmakingGame MisoString MisoString MisoString Bool (Maybe Double) (Maybe Double)
    -- ^ invCode uuid qrDataUrl isRated creatorRating creatorRd
  -- Match interest (passive side)
  | ToggleMatchInterest
  | MatchInterestChange Value
  | MatchInterestSubscribed Channel
  | MatchInterestError MisoString
  | MatchInterestInitialLoad Value
  | MatchInterestInitialError MisoString
  | ViewMatchDetails GameRow
  | AcceptMatch GameRow
  | DeclineMatch MisoString
  | DeclineMatchUpdated Value
  | DeclineMatchError MisoString
  | DismissMatchToast
  | ShowReadyPopover
  | DismissReadyPopover
  | ConfirmReadyPopover
  | ConfirmMatchFilters
  | SetMatchAny Bool
  | SetMatchWantRated MisoString
  | SetMatchWantTimed MisoString
  | SetMatchWantSide MisoString
  -- Replay / Resume
  | GotoReplay MisoString
  | GotoPlay MisoString
  -- View mode (replay only; game component handles its own)
  | DocumentDblClick
  | ToggleZenMode
  | DismissZenHint
  | ToggleFullscreen
  | Undo
  -- Lounge
  | GotoLounge
  | LoungeOpenLoaded Value
  | LoungeLiveLoaded Value
  | LoungeLiveFiltered [GameRow]
  | LoungeLoadError MisoString
  | LoungeRealtimeChange Value
  | LoungeRealtimeSubscribed Channel
  | LoungeRealtimeError MisoString
  | SetLoungeFilter (Maybe MisoString)
  | JoinFromLounge MisoString
  -- Home
  | SetHomeCodeInput MisoString
  | SubmitHomeCode
  | PlayVariant BoardVariant
  -- Rankings / Player detail
  | RankingsLoaded Value
  | RankingsLoadError MisoString
  | GotoPlayer MisoString
  | PlayerProfileLoaded Value
  | PlayerProfileLoadError MisoString
  | PlayerGamesLoaded Value
  | PlayerGamesLoadError MisoString
  -- Push notifications (app-level)
  | TogglePushPopover
  | DismissPushPopover
  | EnablePushNotifications
  | PushPermissionResult MisoString   -- "granted" / "denied" / error
  | PushSubscriptionReady MisoString  -- subscription JSON
  | PushSubscriptionSaved
  | PushSubscriptionError MisoString
  | InitPushStatus MisoString Bool Bool Bool Bool Bool  -- permissionState, isBrave, isFirefox, isSafari, isEdge, isMacOS
  | ShowPushBraveHelp
  | BackFromPushBraveHelp
  -- Tournament list
  | GotoTournaments
  | TournamentsLoaded Value
  | TournamentsLoadError MisoString
  -- Tournament detail
  | GotoTournament MisoString
  | TournamentLoaded Value
  | TournamentPlayersLoaded Value
  | TournamentPairingsLoaded Value
  | TournamentLoadError MisoString
  | TournamentRealtimeChange Value
  | TournamentRealtimeSubscribed Channel
  | TournamentRealtimeError MisoString
  | SetTournamentRound Int
  -- Tournament creation
  | GotoCreateTournament
  | SetTFormName MisoString
  | SetTFormDescription MisoString
  | SetTFormFormat MisoString
  | SetTFormVariant BoardVariant
  | SetTFormTimeControl TimeControl
  | SetTFormIsRated Bool
  | SetTFormMaxPlayers MisoString
  | SetTFormIsPrivate Bool
  | SetTFormRoundInterval Int
  | SetTFormForfeitTimeout Int
  | CreateTournament
  | TournamentCreated Value
  | TournamentCreateError MisoString
  -- Participation
  | JoinTournament MisoString
  | TournamentJoined Value
  | TournamentJoinError MisoString
  | LeaveTournament MisoString
  | CancelTournament MisoString
  | ConfirmTournamentAction (Maybe MisoString)
  | TournamentActionDone Value
  | TournamentActionError MisoString
  -- Organizer
  | StartTournament MisoString
  | CopyTournamentLink MisoString
  | TournamentStarted Value
  | TournamentStartError MisoString
  -- Private join
  | SetTournamentCodeInput MisoString
  | LookupTournamentByCode
  | TournamentByCodeLoaded Value
  -- Game component mailbox
  | GameMailbox Value
