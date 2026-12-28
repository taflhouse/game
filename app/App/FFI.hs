{-# LANGUAGE CPP #-}
module App.FFI
  ( -- * Raw FFI
    js_playMoveSound
  , js_playCaptureSound
  , js_playJoinSound
  , js_scrollToTop
  , js_accountReady
  , js_takeExpiredLink
  , js_takePasswordReset
  , js_reducedMotion
  , js_playWinSound
  , js_playLoseSound
  , js_playDrawSound
  , js_loadLocalGames
  , js_clearLocalGames
  , js_toggleFullscreen
  , js_enterFullscreen
  , js_exitFullscreen
  , js_onDocumentDblClick
  , js_onKeyboardShortcut
  , js_onAppResume
  , js_clearAppResume
  , js_startGameClock
  , js_stopGameClock
  , js_startDailyClock
  , js_animatePieceMove
    -- * Voice / Broadcast FFI
  , js_subscribeBroadcast
  , js_sendBroadcast
  , js_voiceGetUserMedia
  , js_voiceCreatePeerConnection
  , js_voiceAddStreamToPc
  , js_voiceCreateOffer
  , js_voiceCreateAnswer
  , js_voiceSetRemoteAnswer
  , js_voiceAddIceCandidate
  , js_voiceTeardown
  , js_voiceToggleMute
    -- * Video FFI
  , js_voiceGetVideoMedia
  , js_voiceAddVideoToPc
  , js_voiceRemoveVideoFromPc
  , js_voiceStopVideoStream
  , js_voiceAttachLocalVideo
  , js_voiceDetachLocalVideo
  , js_playAudioFromStream
  , js_createRemoteVideo
  , js_removeRemoteVideo
    -- * PiP drag
  , js_makePipDraggable
  , js_clearPipDragTransform
    -- * Push notifications
  , js_subscribeToPush
  , js_savePushSubscription
  , js_requestNotificationPermission
  , js_getNotificationPermissionState
  , js_isBraveBrowser
  , js_isFirefoxBrowser
  , js_isSafariBrowser
  , js_isEdgeBrowser
  , js_isMacOS
    -- * Supabase RPC
  , js_runSupabaseRpc
  , js_invokeEdgeFunction
    -- * Timer
  , js_setInterval
  , js_clearInterval
    -- * Wrapped helpers
  , js_generateUUID
  , js_copyToClipboard
  , js_setPageMeta
  , js_getOrigin
  , js_getHostname
  , js_setTheme
  , js_getThemeMode
  , js_themeTipDue
  , js_dismissThemeTip
  , js_generateQRDataURL
  , js_nowISO
  , js_elapsedMs
  , js_addSecondsISO
  , js_formatDeadline
  , js_formatDate
  , generateInviteCode
  , guestNameFromId
  , saveLocalGameIO
  , js_setLocalStorage
  , js_getLocalStorage
  ) where

import Control.Monad (void)
import System.IO.Unsafe (unsafePerformIO)
import Miso.String (MisoString, ms, fromMisoString)
import Miso.JSON (Value)
import Miso.DSL (JSVal, toJSVal, fromJSValUnchecked, jsg, (#), Function(..))

-- ---------------------------------------------------------------------------
-- FFI declarations
-- ---------------------------------------------------------------------------
-- NOTE: We use JSVal instead of Function in foreign imports because the
-- GHC WASM backend's C stub generator does not emit the HsFunction type
-- when the foreign import lives outside the Main module.  Haskell wrappers
-- below re-expose the original Function-based API.

#ifdef WASM
foreign import javascript unsafe "globalThis.playMoveSound()"
  js_playMoveSound :: IO ()
foreign import javascript unsafe "globalThis.playCaptureSound($1)"
  js_playCaptureSound :: Bool -> IO ()
foreign import javascript unsafe "if (!document.getElementById('saved-page')) document.getElementById('app-scroll')?.scrollTo(0,0)"
  js_scrollToTop :: IO ()
foreign import javascript unsafe "globalThis.accountReady()"
  js_accountReady :: IO ()
foreign import javascript unsafe "globalThis.takeExpiredLink()"
  js_takeExpiredLink_raw :: IO JSVal
foreign import javascript unsafe "globalThis.takePasswordReset()"
  js_takePasswordReset :: IO Bool
foreign import javascript unsafe "matchMedia('(prefers-reduced-motion: reduce)').matches"
  js_reducedMotion :: IO Bool
foreign import javascript unsafe "globalThis.playJoinSound()"
  js_playJoinSound :: IO ()
foreign import javascript unsafe "globalThis.playWinSound()"
  js_playWinSound :: IO ()
foreign import javascript unsafe "globalThis.playLoseSound()"
  js_playLoseSound :: IO ()
foreign import javascript unsafe "globalThis.playDrawSound()"
  js_playDrawSound :: IO ()
foreign import javascript unsafe "globalThis.setTheme($1)"
  js_setTheme_raw :: JSVal -> IO ()
foreign import javascript unsafe "globalThis.getThemeMode()"
  js_getThemeMode_raw :: IO JSVal
foreign import javascript unsafe "globalThis.themeTipDue()"
  js_themeTipDue :: IO Bool
foreign import javascript unsafe "globalThis.dismissThemeTip()"
  js_dismissThemeTip :: IO ()
foreign import javascript unsafe "globalThis.loadLocalGames($1,$2)"
  js_loadLocalGames_ffi :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.clearLocalGames()"
  js_clearLocalGames :: IO ()
foreign import javascript unsafe "globalThis.generateUUID()"
  js_generateUUID_raw :: IO JSVal
foreign import javascript unsafe "globalThis.setPageMeta($1, $2, $3)"
  js_setPageMeta_raw :: JSVal -> JSVal -> JSVal -> IO Bool
foreign import javascript unsafe "globalThis.copyToClipboard($1)"
  js_copyToClipboard_raw :: JSVal -> IO ()
foreign import javascript unsafe "globalThis.location.origin"
  js_getOrigin_raw :: IO JSVal
foreign import javascript unsafe "globalThis.location.hostname"
  js_getHostname_raw :: IO JSVal
foreign import javascript unsafe "globalThis.generateQRDataURL($1)"
  js_generateQRDataURL_raw :: JSVal -> IO JSVal
foreign import javascript unsafe "globalThis.toggleFullscreen()"
  js_toggleFullscreen :: IO ()
foreign import javascript unsafe "globalThis.enterFullscreen()"
  js_enterFullscreen :: IO ()
foreign import javascript unsafe "globalThis.exitFullscreen()"
  js_exitFullscreen :: IO ()
foreign import javascript unsafe "globalThis.onDocumentDblClick($1)"
  js_onDocumentDblClick_ffi :: JSVal -> IO ()
foreign import javascript unsafe "globalThis.onKeyboardShortcut($1)"
  js_onKeyboardShortcut_ffi :: JSVal -> IO ()
foreign import javascript unsafe "globalThis.onAppResume($1)"
  js_onAppResume_ffi :: JSVal -> IO ()
foreign import javascript unsafe "globalThis.clearAppResume()"
  js_clearAppResume :: IO ()
foreign import javascript unsafe "globalThis.nowISO()"
  js_nowISO_raw :: IO JSVal
foreign import javascript unsafe "globalThis.elapsedMs($1)"
  js_elapsedMs_raw :: JSVal -> IO Int
foreign import javascript unsafe "globalThis.addSecondsISO($1,$2)"
  js_addSecondsISO_raw :: JSVal -> Int -> IO JSVal
foreign import javascript unsafe "globalThis.startGameClock($1,$2,$3,$4,$5,$6)"
  js_startGameClock_ffi :: Int -> Int -> JSVal -> JSVal -> JSVal -> JSVal -> IO Int
foreign import javascript unsafe "globalThis.stopGameClock($1)"
  js_stopGameClock :: Int -> IO ()
foreign import javascript unsafe "globalThis.formatDeadline($1)"
  js_formatDeadline_raw :: JSVal -> IO JSVal
foreign import javascript unsafe "globalThis.formatDate($1)"
  js_formatDate_raw :: JSVal -> IO JSVal
foreign import javascript unsafe "globalThis.startDailyClock($1)"
  js_startDailyClock_ffi :: JSVal -> IO Int
foreign import javascript unsafe "globalThis.animatePieceMove($1,$2,$3,$4,$5)"
  js_animatePieceMove :: Int -> Int -> Int -> Int -> Int -> IO ()

-- Voice / Broadcast
foreign import javascript unsafe "globalThis.subscribeBroadcast($1,$2,$3,$4,$5)"
  js_subscribeBroadcast_ffi :: JSVal -> JSVal -> JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.sendBroadcast($1,$2,$3)"
  js_sendBroadcast_ffi :: JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceGetUserMedia($1,$2)"
  js_voiceGetUserMedia_ffi :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceCreatePeerConnection($1,$2)"
  js_voiceCreatePeerConnection_ffi :: JSVal -> JSVal -> IO JSVal
foreign import javascript unsafe "globalThis.voiceAddStreamToPc($1,$2)"
  js_voiceAddStreamToPc :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceCreateOffer($1,$2,$3)"
  js_voiceCreateOffer_ffi :: JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceCreateAnswer($1,$2,$3,$4)"
  js_voiceCreateAnswer_ffi :: JSVal -> JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceSetRemoteAnswer($1,$2,$3,$4)"
  js_voiceSetRemoteAnswer_ffi :: JSVal -> JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceAddIceCandidate($1,$2,$3,$4)"
  js_voiceAddIceCandidate_ffi :: JSVal -> JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceTeardown($1,$2)"
  js_voiceTeardown :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.voiceToggleMute($1)"
  js_voiceToggleMute_raw :: JSVal -> IO Bool

-- Video
foreign import javascript unsafe "globalThis.voiceGetVideoMedia($1,$2)"
  js_voiceGetVideoMedia_ffi2 :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "$2.getVideoTracks().forEach(function(t){$1.addTrack(t,$2)})"
  js_voiceAddVideoToPc :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "$1.getSenders().forEach(function(s){if(s.track&&s.track.kind==='video')$1.removeTrack(s)})"
  js_voiceRemoveVideoFromPc :: JSVal -> IO ()
foreign import javascript unsafe "$1.getTracks().forEach(function(t){t.stop()})"
  js_voiceStopVideoStream :: JSVal -> IO ()
foreign import javascript unsafe "var c=document.getElementById('local-video-preview');if(c){var o=document.getElementById('local-video-element');if(o)o.remove();var v=document.createElement('video');v.id='local-video-element';v.srcObject=$1;v.autoplay=true;v.playsInline=true;v.muted=true;v.style.cssText='width:100%;height:100%;object-fit:cover;border-radius:inherit;transform:scaleX(-1)';c.appendChild(v)}"
  js_voiceAttachLocalVideo :: JSVal -> IO ()
foreign import javascript unsafe "var e=document.getElementById('local-video-element');if(e)e.remove()"
  js_voiceDetachLocalVideo :: IO ()
foreign import javascript unsafe "var a=new Audio();a.srcObject=$1;a.play().catch(function(){})"
  js_playAudioFromStream :: JSVal -> IO ()
foreign import javascript unsafe "var c=document.getElementById('remote-video-pip');if(c){var o=document.getElementById('remote-video-element');if(o)o.remove();var v=document.createElement('video');v.id='remote-video-element';v.srcObject=$1;v.autoplay=true;v.playsInline=true;v.muted=true;v.style.cssText='width:100%;height:100%;object-fit:cover;border-radius:inherit';c.appendChild(v)}"
  js_createRemoteVideo :: JSVal -> IO ()
foreign import javascript unsafe "var e=document.getElementById('remote-video-element');if(e)e.remove()"
  js_removeRemoteVideo :: IO ()

-- PiP drag
foreign import javascript unsafe "globalThis.makePipDraggable()"
  js_makePipDraggable :: IO ()
foreign import javascript unsafe "globalThis.clearPipDragTransform()"
  js_clearPipDragTransform :: IO ()

-- Push notifications
foreign import javascript unsafe "globalThis.subscribeToPush($1,$2)"
  js_subscribeToPush_ffi :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.savePushSubscription($1,$2,$3,$4)"
  js_savePushSubscription_ffi :: JSVal -> JSVal -> JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.requestNotificationPermission($1,$2)"
  js_requestNotificationPermission_ffi :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "globalThis.getNotificationPermissionState()"
  js_getNotificationPermissionState_raw :: IO JSVal
foreign import javascript unsafe "globalThis.isBraveBrowser()"
  js_isBraveBrowser_raw :: IO Bool
foreign import javascript unsafe "globalThis.isFirefoxBrowser()"
  js_isFirefoxBrowser_raw :: IO Bool
foreign import javascript unsafe "globalThis.isSafariBrowser()"
  js_isSafariBrowser_raw :: IO Bool
foreign import javascript unsafe "globalThis.isEdgeBrowser()"
  js_isEdgeBrowser_raw :: IO Bool
foreign import javascript unsafe "globalThis.isMacOS()"
  js_isMacOS_raw :: IO Bool

-- Supabase RPC
foreign import javascript unsafe "globalThis.runSupabaseRpc($1,$2,$3,$4)"
  js_runSupabaseRpc_ffi :: JSVal -> JSVal -> JSVal -> JSVal -> IO ()

-- Supabase Edge Functions
foreign import javascript unsafe "globalThis.invokeEdgeFunction($1,$2,$3,$4)"
  js_invokeEdgeFunction_ffi :: JSVal -> JSVal -> JSVal -> JSVal -> IO ()

-- Timer
foreign import javascript unsafe "setInterval($1,$2)"
  js_setInterval_ffi :: JSVal -> Int -> IO Int
foreign import javascript unsafe "clearInterval($1)"
  js_clearInterval :: Int -> IO ()

js_subscribeToPush :: Function -> Function -> IO ()
js_subscribeToPush (Function a) (Function b) = js_subscribeToPush_ffi a b

js_savePushSubscription :: MisoString -> MisoString -> Function -> Function -> IO ()
js_savePushSubscription subJson userId (Function okCb) (Function errCb) = do
  sjv <- toJSVal subJson
  ujv <- toJSVal userId
  js_savePushSubscription_ffi sjv ujv okCb errCb

js_requestNotificationPermission :: Function -> Function -> IO ()
js_requestNotificationPermission (Function a) (Function b) = js_requestNotificationPermission_ffi a b

js_getNotificationPermissionState :: IO MisoString
js_getNotificationPermissionState = fromJSValUnchecked =<< js_getNotificationPermissionState_raw

js_isBraveBrowser :: IO Bool
js_isBraveBrowser = js_isBraveBrowser_raw

js_isFirefoxBrowser :: IO Bool
js_isFirefoxBrowser = js_isFirefoxBrowser_raw

js_isSafariBrowser :: IO Bool
js_isSafariBrowser = js_isSafariBrowser_raw

js_isEdgeBrowser :: IO Bool
js_isEdgeBrowser = js_isEdgeBrowser_raw

js_isMacOS :: IO Bool
js_isMacOS = js_isMacOS_raw

js_runSupabaseRpc :: MisoString -> Value -> Function -> Function -> IO ()
js_runSupabaseRpc fnName params (Function okCb) (Function errCb) = do
  fnJsv <- toJSVal fnName
  paramsJsv <- toJSVal params
  js_runSupabaseRpc_ffi fnJsv paramsJsv okCb errCb

js_invokeEdgeFunction :: MisoString -> Value -> Function -> Function -> IO ()
js_invokeEdgeFunction fnName body (Function okCb) (Function errCb) = do
  fnJsv <- toJSVal fnName
  bodyJsv <- toJSVal body
  js_invokeEdgeFunction_ffi fnJsv bodyJsv okCb errCb

js_setInterval :: Function -> Int -> IO Int
js_setInterval (Function a) ms = js_setInterval_ffi a ms

js_loadLocalGames :: Function -> Function -> IO ()
js_loadLocalGames (Function a) (Function b) = js_loadLocalGames_ffi a b

js_onDocumentDblClick :: Function -> IO ()
js_onDocumentDblClick (Function a) = js_onDocumentDblClick_ffi a

js_onAppResume :: Function -> IO ()
js_onAppResume (Function a) = js_onAppResume_ffi a

js_onKeyboardShortcut :: Function -> IO ()
js_onKeyboardShortcut (Function a) = js_onKeyboardShortcut_ffi a

js_startGameClock :: Int -> Int -> JSVal -> JSVal -> Function -> Function -> IO Int
js_startGameClock a b c d (Function e) (Function f) = js_startGameClock_ffi a b c d e f

js_startDailyClock :: Function -> IO Int
js_startDailyClock (Function a) = js_startDailyClock_ffi a

js_subscribeBroadcast :: JSVal -> JSVal -> Function -> Function -> Function -> IO ()
js_subscribeBroadcast a b (Function c) (Function d) (Function e) = js_subscribeBroadcast_ffi a b c d e

js_sendBroadcast :: JSVal -> MisoString -> Value -> IO ()
js_sendBroadcast ch evtName payload = do
  evtJsv <- toJSVal evtName
  payloadJsv <- toJSVal payload
  js_sendBroadcast_ffi ch evtJsv payloadJsv

js_voiceGetUserMedia :: Function -> Function -> IO ()
js_voiceGetUserMedia (Function a) (Function b) = js_voiceGetUserMedia_ffi a b

js_voiceCreatePeerConnection :: Function -> Function -> IO JSVal
js_voiceCreatePeerConnection (Function a) (Function b) = js_voiceCreatePeerConnection_ffi a b

js_voiceCreateOffer :: JSVal -> Function -> Function -> IO ()
js_voiceCreateOffer pc (Function a) (Function b) = js_voiceCreateOffer_ffi pc a b

js_voiceCreateAnswer :: JSVal -> JSVal -> Function -> Function -> IO ()
js_voiceCreateAnswer pc sdp (Function a) (Function b) = js_voiceCreateAnswer_ffi pc sdp a b

js_voiceSetRemoteAnswer :: JSVal -> JSVal -> Function -> Function -> IO ()
js_voiceSetRemoteAnswer pc sdp (Function a) (Function b) = js_voiceSetRemoteAnswer_ffi pc sdp a b

js_voiceAddIceCandidate :: JSVal -> JSVal -> Function -> Function -> IO ()
js_voiceAddIceCandidate pc cand (Function a) (Function b) = js_voiceAddIceCandidate_ffi pc cand a b

js_voiceToggleMute :: JSVal -> IO Bool
js_voiceToggleMute = js_voiceToggleMute_raw

js_voiceGetVideoMedia :: Function -> Function -> IO ()
js_voiceGetVideoMedia (Function a) (Function b) = js_voiceGetVideoMedia_ffi2 a b

foreign import javascript unsafe "localStorage.setItem($1,$2)"
  js_setLocalStorage_raw :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "localStorage.getItem($1) || ''"
  js_getLocalStorage_raw :: JSVal -> IO JSVal

#else
js_playMoveSound :: IO ()
js_playMoveSound = pure ()
js_playCaptureSound :: Bool -> IO ()
js_playCaptureSound _ = pure ()
js_scrollToTop :: IO ()
js_scrollToTop = pure ()
js_accountReady :: IO ()
js_accountReady = pure ()
js_takeExpiredLink_raw :: IO JSVal
js_takeExpiredLink_raw = toJSVal ("" :: MisoString)
js_takePasswordReset :: IO Bool
js_takePasswordReset = pure False
js_reducedMotion :: IO Bool
js_reducedMotion = pure False
js_playJoinSound :: IO ()
js_playJoinSound = pure ()
js_playWinSound :: IO ()
js_playWinSound = pure ()
js_playLoseSound :: IO ()
js_playLoseSound = pure ()
js_playDrawSound :: IO ()
js_playDrawSound = pure ()
js_setTheme_raw :: JSVal -> IO ()
js_setTheme_raw _ = pure ()
js_getThemeMode_raw :: IO JSVal
js_getThemeMode_raw = toJSVal ("light" :: MisoString)
js_themeTipDue :: IO Bool
js_themeTipDue = pure False
js_dismissThemeTip :: IO ()
js_dismissThemeTip = pure ()
js_loadLocalGames :: Function -> Function -> IO ()
js_loadLocalGames _ _ = pure ()
js_clearLocalGames :: IO ()
js_clearLocalGames = pure ()
js_generateUUID_raw :: IO JSVal
js_generateUUID_raw = toJSVal ("00000000-0000-0000-0000-000000000000" :: MisoString)
js_setPageMeta_raw :: JSVal -> JSVal -> JSVal -> IO Bool
js_setPageMeta_raw _ _ _ = pure True
js_copyToClipboard_raw :: JSVal -> IO ()
js_copyToClipboard_raw _ = pure ()
js_getOrigin_raw :: IO JSVal
js_getOrigin_raw = toJSVal ("http://localhost:8080" :: MisoString)
js_getHostname_raw :: IO JSVal
js_getHostname_raw = toJSVal ("localhost" :: MisoString)
js_generateQRDataURL_raw :: JSVal -> IO JSVal
js_generateQRDataURL_raw _ = toJSVal ("" :: MisoString)
js_toggleFullscreen :: IO ()
js_toggleFullscreen = pure ()
js_enterFullscreen :: IO ()
js_enterFullscreen = pure ()
js_exitFullscreen :: IO ()
js_exitFullscreen = pure ()
js_onDocumentDblClick :: Function -> IO ()
js_onDocumentDblClick _ = pure ()

js_onAppResume :: Function -> IO ()
js_onAppResume _ = pure ()

js_clearAppResume :: IO ()
js_clearAppResume = pure ()
js_onKeyboardShortcut :: Function -> IO ()
js_onKeyboardShortcut _ = pure ()
js_nowISO_raw :: IO JSVal
js_nowISO_raw = toJSVal ("" :: MisoString)
js_elapsedMs_raw :: JSVal -> IO Int
js_elapsedMs_raw _ = pure 0
js_addSecondsISO_raw :: JSVal -> Int -> IO JSVal
js_addSecondsISO_raw v _ = pure v
js_startGameClock :: Int -> Int -> JSVal -> JSVal -> Function -> Function -> IO Int
js_startGameClock _ _ _ _ _ _ = pure 0
js_stopGameClock :: Int -> IO ()
js_stopGameClock _ = pure ()
js_formatDeadline_raw :: JSVal -> IO JSVal
js_formatDeadline_raw _ = toJSVal ("" :: MisoString)
js_formatDate_raw :: JSVal -> IO JSVal
js_formatDate_raw _ = toJSVal ("" :: MisoString)
js_startDailyClock :: Function -> IO Int
js_startDailyClock _ = pure 0
js_animatePieceMove :: Int -> Int -> Int -> Int -> Int -> IO ()
js_animatePieceMove _ _ _ _ _ = pure ()
-- Voice / Broadcast stubs
js_subscribeBroadcast :: JSVal -> JSVal -> Function -> Function -> Function -> IO ()
js_subscribeBroadcast _ _ _ _ _ = pure ()
js_sendBroadcast :: JSVal -> MisoString -> Value -> IO ()
js_sendBroadcast _ _ _ = pure ()
js_voiceGetUserMedia :: Function -> Function -> IO ()
js_voiceGetUserMedia _ _ = pure ()
js_voiceCreatePeerConnection :: Function -> Function -> IO JSVal
js_voiceCreatePeerConnection _ _ = toJSVal ("" :: MisoString)
js_voiceAddStreamToPc :: JSVal -> JSVal -> IO ()
js_voiceAddStreamToPc _ _ = pure ()
js_voiceCreateOffer :: JSVal -> Function -> Function -> IO ()
js_voiceCreateOffer _ _ _ = pure ()
js_voiceCreateAnswer :: JSVal -> JSVal -> Function -> Function -> IO ()
js_voiceCreateAnswer _ _ _ _ = pure ()
js_voiceSetRemoteAnswer :: JSVal -> JSVal -> Function -> Function -> IO ()
js_voiceSetRemoteAnswer _ _ _ _ = pure ()
js_voiceAddIceCandidate :: JSVal -> JSVal -> Function -> Function -> IO ()
js_voiceAddIceCandidate _ _ _ _ = pure ()
js_voiceTeardown :: JSVal -> JSVal -> IO ()
js_voiceTeardown _ _ = pure ()
js_voiceToggleMute :: JSVal -> IO Bool
js_voiceToggleMute _ = pure True
-- Video stubs
js_voiceGetVideoMedia :: Function -> Function -> IO ()
js_voiceGetVideoMedia _ _ = pure ()
js_voiceAddVideoToPc :: JSVal -> JSVal -> IO ()
js_voiceAddVideoToPc _ _ = pure ()
js_voiceRemoveVideoFromPc :: JSVal -> IO ()
js_voiceRemoveVideoFromPc _ = pure ()
js_voiceStopVideoStream :: JSVal -> IO ()
js_voiceStopVideoStream _ = pure ()
js_voiceAttachLocalVideo :: JSVal -> IO ()
js_voiceAttachLocalVideo _ = pure ()
js_voiceDetachLocalVideo :: IO ()
js_voiceDetachLocalVideo = pure ()
js_playAudioFromStream :: JSVal -> IO ()
js_playAudioFromStream _ = pure ()
js_createRemoteVideo :: JSVal -> IO ()
js_createRemoteVideo _ = pure ()
js_removeRemoteVideo :: IO ()
js_removeRemoteVideo = pure ()
-- PiP drag stubs
js_makePipDraggable :: IO ()
js_makePipDraggable = pure ()
js_clearPipDragTransform :: IO ()
js_clearPipDragTransform = pure ()
-- Push notification stubs
js_subscribeToPush :: Function -> Function -> IO ()
js_subscribeToPush _ _ = pure ()
js_savePushSubscription :: MisoString -> MisoString -> Function -> Function -> IO ()
js_savePushSubscription _ _ _ _ = pure ()
js_requestNotificationPermission :: Function -> Function -> IO ()
js_requestNotificationPermission _ _ = pure ()
js_getNotificationPermissionState :: IO MisoString
js_getNotificationPermissionState = pure "default"
js_isBraveBrowser :: IO Bool
js_isBraveBrowser = pure False
js_isFirefoxBrowser :: IO Bool
js_isFirefoxBrowser = pure False
js_isSafariBrowser :: IO Bool
js_isSafariBrowser = pure False
js_isEdgeBrowser :: IO Bool
js_isEdgeBrowser = pure False
js_isMacOS :: IO Bool
js_isMacOS = pure False
-- Supabase RPC stub
js_runSupabaseRpc :: MisoString -> Value -> Function -> Function -> IO ()
js_runSupabaseRpc _ _ _ _ = pure ()
js_invokeEdgeFunction :: MisoString -> Value -> Function -> Function -> IO ()
js_invokeEdgeFunction _ _ _ _ = pure ()
-- Timer stubs
js_setInterval :: Function -> Int -> IO Int
js_setInterval _ _ = pure 0
js_clearInterval :: Int -> IO ()
js_clearInterval _ = pure ()
js_setLocalStorage_raw :: JSVal -> JSVal -> IO ()
js_setLocalStorage_raw _ _ = pure ()
js_getLocalStorage_raw :: JSVal -> IO JSVal
js_getLocalStorage_raw _ = toJSVal ("" :: MisoString)
#endif

-- ---------------------------------------------------------------------------
-- Wrapped helpers
-- ---------------------------------------------------------------------------

js_generateUUID :: IO MisoString
js_generateUUID = fromJSValUnchecked =<< js_generateUUID_raw

-- | Title, description and address ("" for pages kept out of search). False if
-- the address isn't the one open, as when the app has yet to read it.
js_setPageMeta :: MisoString -> MisoString -> MisoString -> IO Bool
js_setPageMeta title description path = do
  t <- toJSVal title
  d <- toJSVal description
  p <- toJSVal path
  js_setPageMeta_raw t d p

js_copyToClipboard :: MisoString -> IO ()
js_copyToClipboard s = toJSVal s >>= js_copyToClipboard_raw

js_takeExpiredLink :: IO MisoString
js_takeExpiredLink = fromJSValUnchecked =<< js_takeExpiredLink_raw

js_getOrigin :: IO MisoString
js_getOrigin = fromJSValUnchecked =<< js_getOrigin_raw

-- | Current page hostname (e.g. "taflhouse.com", "qa.taflhouse.com"). Stable
-- for the lifetime of a page load, so it's safe to read as a pure value.
{-# NOINLINE js_getHostname #-}
js_getHostname :: MisoString
js_getHostname = unsafePerformIO $ fromJSValUnchecked =<< js_getHostname_raw

-- | Set the color theme: "light", "dark", or "system" (follow the OS).
js_setTheme :: MisoString -> IO ()
js_setTheme mode = toJSVal mode >>= js_setTheme_raw

-- | Current theme mode, as stored (or "light" if nothing is stored).
js_getThemeMode :: IO MisoString
js_getThemeMode = fromJSValUnchecked =<< js_getThemeMode_raw

js_generateQRDataURL :: MisoString -> IO MisoString
js_generateQRDataURL s = do
  v <- toJSVal s
  fromJSValUnchecked =<< js_generateQRDataURL_raw v

js_nowISO :: IO MisoString
js_nowISO = fromJSValUnchecked =<< js_nowISO_raw

js_elapsedMs :: MisoString -> IO Int
js_elapsedMs s = toJSVal s >>= js_elapsedMs_raw

js_addSecondsISO :: MisoString -> Int -> IO MisoString
js_addSecondsISO s sec = do
  sv <- toJSVal s
  fromJSValUnchecked =<< js_addSecondsISO_raw sv sec

js_formatDeadline :: MisoString -> MisoString
js_formatDeadline s = unsafePerformIO $ do
  sv <- toJSVal s
  fromJSValUnchecked =<< js_formatDeadline_raw sv

js_formatDate :: MisoString -> MisoString
js_formatDate s = unsafePerformIO $ do
  sv <- toJSVal s
  fromJSValUnchecked =<< js_formatDate_raw sv

-- | Generate a short random invite code (8 chars from UUID).
generateInviteCode :: IO MisoString
generateInviteCode = do
  uuid <- js_generateUUID
  let str = fromMisoString uuid :: String
      code = filter (/= '-') (take 8 str)
  pure (ms code)

-- | Generate a guest display name from a user ID.
guestNameFromId :: MisoString -> MisoString
guestNameFromId uid = "Guest-" <> ms (take 8 (filter (/= '-') (fromMisoString uid :: String)))

-- | Save a game record to localStorage via the Miso DSL.
saveLocalGameIO :: Value -> IO ()
saveLocalGameIO gameData = do
  val <- toJSVal gameData
  void $ jsg "globalThis" # "saveLocalGame" $ val

-- | Set a key in localStorage.
js_setLocalStorage :: MisoString -> MisoString -> IO ()
js_setLocalStorage key value = do
  kv <- toJSVal key
  vv <- toJSVal value
  js_setLocalStorage_raw kv vv

-- | Get a key from localStorage. Returns "" if not found.
js_getLocalStorage :: MisoString -> IO MisoString
js_getLocalStorage key = do
  kv <- toJSVal key
  fromJSValUnchecked =<< js_getLocalStorage_raw kv
