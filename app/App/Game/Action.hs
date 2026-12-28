module App.Game.Action (GameAction(..)) where

import Miso.String (MisoString)
import Miso.JSON (Value)
import Miso.DSL (JSVal)
import Supabase.Miso.Realtime (Channel)
import Supabase.Miso.Auth (AuthResponse)

import Tafl.Board (Coords, MoveAction)

import App.Game.Model (VideoViewMode)

data GameAction
  = GameMount
  | GameUnmount
  -- Game play
  | GCellClicked Coords
  | GAiMoveComplete MoveAction
  | GGotoMove Int
  | GUndo
  | GPoofsDone
  | GConfettiDone
  | GClearArrows
  -- Multiplayer
  | GRealtimeChange Value
  | GPresenceSync Value
  | GRealtimeSubscribed Channel
  | GRealtimeError MisoString
    -- Resync: refetch the game row when realtime may have missed something
  | GResyncGame
  | GResyncTick
  | GResyncTimerStarted Int
  | GResyncLoaded Value
  | GResyncError MisoString
  | GMoveUpdated Value
  | GMoveUpdateError MisoString
  | GWriteMpMoveWithClock MisoString (Maybe MisoString)
  | GCompleteJoinWithClock MisoString MisoString MisoString (Maybe MisoString)
    -- ^ (uid, displayName, nowStr, mDeadlineStr)
  | GResign
  | GOfferDraw
  | GAcceptDraw
  | GDeclineDraw
  | GCopyGameLink
  | GCopyInviteCode MisoString
  | GSetQrDataUrl MisoString
  -- Time control
  | GClockTick Int Int
  | GClockTimeout MisoString
  | GClockStarted Int
  | GStopClock
  | GDailyTick
  -- View mode
  | GToggleZenMode
  | GDismissZenHint
  | GToggleFullscreen
  -- Persistence
  | GInsertGame Value
  | GGameSaved Value
  | GGameSaveError MisoString
  | GGameCreated Value
  | GGameCreateError MisoString
  -- Chat
  | GToggleChat
  | GSetChatInput MisoString
  | GSendChat
  | GSetChatNameInput MisoString
  | GConfirmChatName
  | GChatAnonSuccess AuthResponse
  | GChatAnonError MisoString
  | GChatInserted Value
  | GChatInsertError MisoString
  | GChatReceived Value
  | GChatSubscribed Channel
  | GChatError MisoString
  | GToggleSpectatorChat
  | GChatHistoryLoaded Value
  | GChatHistoryError MisoString
  -- Voice chat
  | GVoiceInvite
  | GVoiceAccept
  | GVoiceDecline
  | GVoiceEnd
  | GVoiceToggleMute
  | GVoiceBroadcastReceived Value
  | GVoiceBroadcastSubscribed Channel
  | GVoiceBroadcastError MisoString
  | GVoiceGotMedia JSVal
  | GVoiceMediaError MisoString
  | GVoiceOfferCreated MisoString
  | GVoiceOfferError MisoString
  | GVoiceAnswerCreated MisoString
  | GVoiceAnswerError MisoString
  | GVoiceRemoteAnswerSet
  | GVoiceRemoteAnswerError MisoString
  | GVoiceIceCandidate MisoString
  | GVoiceIceCandidateAdded
  | GVoiceIceCandidateError MisoString
  | GVoiceRemoteTrack
  -- Video
  | GVideoToggleCamera
  | GVideoGotMedia JSVal
  | GVideoMediaError MisoString
  | GVideoRemoteTrackOn
  | GVideoRemoteTrackOff
  | GVideoSetViewMode VideoViewMode
  -- Rating
  | GRatingUpdated Value
  | GRatingUpdateError MisoString
  -- Presence
  | GDismissNotice
  -- Rematch
  | GRequestRematch
  | GAcceptRematch
  | GDeclineRematch
  | GRematchCreated MisoString MisoString -- finished game, new game
  | GRematchInserted Value
  | GRematchInsertError MisoString
  -- Matchmaking
  | GMatchmakingTick
  | GMatchmakingTimerStarted Int
  | GCancelMatchmaking
  | GMatchmakingCancelled Value
  | GMatchmakingCancelError MisoString
  | GAcceptAiFallback
  | GKeepSearching
  -- Push notifications
  | GPushPermissionGranted
  | GPushPermissionDenied MisoString
  | GPushSubscribed MisoString
  | GPushSubscribeError MisoString
  | GPushSaved
  | GPushSaveError MisoString
  -- Internal
  | GNoOp
