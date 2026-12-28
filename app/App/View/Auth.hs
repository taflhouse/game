{-# LANGUAGE OverloadedStrings #-}
module App.View.Auth (viewSignIn, viewSignUp, viewNewPassword, viewUsernameGate, viewProfileFailed) where

import Prelude hiding ((.))
import Control.Category ((.))
import Miso
import Miso.CSS (style_)
import Miso.Lens ((^.))
import Miso.Property (textProp)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG

import App.Model
import App.Action

-- These forms never set an input's value. Every redraw would write the model's
-- value back, and a password manager fills the fields faster than the model
-- hears of them, so a redraw in between would empty the password.

-- ---------------------------------------------------------------------------
-- Sign In Screen
-- ---------------------------------------------------------------------------

viewSignIn :: Model -> View Model Action
viewSignIn m =
  H.div_
    [ HP.class_ "flex-1 flex items-center justify-center w-full"
    ]
    [ H.div_
        [ HP.class_ "card p-6 w-full max-w-sm"
        , style_ [("margin-top", "4em")]
        ]
        [ H.h2_
            [ HP.class_ "text-xl font-bold mb-4 text-center"
            ]
            [ text "Sign In" ]
        , H.form_
            [ HP.class_ "flex flex-col gap-3"
            , H.onSubmit DoSignIn
            ]
            [ H.input_
                [ HP.class_ "input w-full"
                , HP.type_ "email"
                , HP.required_ True
                , HP.defaultValue_ (m ^. mAuth . authEmail)
                , HP.placeholder_ "Email"
                , H.onInput SetAuthEmail
                ]
            , H.input_
                [ HP.class_ "input w-full"
                , HP.type_ "password"
                , HP.required_ True
                , HP.placeholder_ "Password"
                , H.onInput SetAuthPassword
                ]
            , case m ^. mAuth . authError of
                Nothing  -> H.div_ [] []
                Just err -> H.div_
                  [ HP.class_ "text-destructive text-sm"
                  ]
                  [ text err ]
            , case m ^. mAuth . authMessage of
                Nothing  -> H.div_ [] []
                Just msg -> H.div_
                  [ HP.class_ "text-emerald-600 dark:text-emerald-400 text-sm"
                  ]
                  [ text msg ]
            , if m ^. mAuth . authLoading
                then H.div_
                  [ HP.class_ "text-center text-muted-foreground text-sm"
                  ]
                  [ text "Loading..." ]
                else H.button_
                  [ HP.class_ "btn w-full"
                  , style_ [("touch-action", "manipulation")]
                  ]
                  [ text "Sign In" ]
            , H.div_
                [ HP.class_ "text-right" ]
                [ H.span_
                    [ HP.class_ "text-sm text-muted-foreground hover:text-foreground cursor-pointer"
                    , SVG.onClick ForgotPassword
                    ]
                    [ text "Forgot password?" ]
                ]
            ]
        , H.div_
            [ HP.class_ "text-center mt-4 text-sm text-muted-foreground"
            ]
            [ text "Don't have an account? "
            , H.span_
                [ HP.class_ "text-foreground underline cursor-pointer"
                , SVG.onClick GotoSignUp
                ]
                [ text "Sign Up" ]
            ]
        ]
    ]

-- ---------------------------------------------------------------------------
-- Sign Up Screen
-- ---------------------------------------------------------------------------

viewSignUp :: Model -> View Model Action
viewSignUp m
  | mLinkExpired m = viewLinkExpired m
  | otherwise =
  H.div_
    [ HP.class_ "flex-1 flex items-center justify-center w-full"
    ]
    [ H.div_
        [ HP.class_ "card p-6 w-full max-w-sm"
        , style_ [("margin-top", "4em")]
        ]
        [ H.h2_
            [ HP.class_ "text-xl font-bold mb-4 text-center"
            ]
            [ text "Sign Up" ]
        , case m ^. mAuth . authMessage of
            -- The email is on its way, so there is nothing left to fill in.
            Just msg -> H.p_
              [ HP.class_ "text-center font-medium", HP.role_ "status", style_ [("margin", "1.5rem 0")] ]
              [ text msg ]
            Nothing -> H.div_
              [ style_ [("display", "flex"), ("flex-direction", "column"), ("gap", "1.5rem")] ]
              [ H.div_
                  [ HP.class_ "text-sm text-muted-foreground" ]
                  [ H.p_ [] [ text "Guests can play and follow every tutorial. An account adds:" ]
                  , H.ul_
                      [ HP.class_ "club-bullets" ]
                      [ H.li_ [] [ text "A rating and a public profile" ]
                      , H.li_ [] [ text "Entry to tournaments" ]
                      , H.li_ [] [ text "A record of your games, with replays" ]
                      ]
                  ]
              , H.form_
                  [ HP.class_ "flex flex-col gap-3"
                  , H.onSubmit DoSignUp
                  ]
                  [ H.input_
                      [ HP.class_ "input w-full"
                      , HP.type_ "email"
                      , HP.required_ True
                      , HP.defaultValue_ (m ^. mAuth . authEmail)
                      , HP.placeholder_ "Email"
                      , H.onInput SetAuthEmail
                      ]
                  , H.input_
                      [ HP.class_ "input w-full"
                      , HP.type_ "password"
                      , HP.required_ True
                      , HP.placeholder_ "Password"
                      , H.onInput SetAuthPassword
                      ]
                  , case m ^. mAuth . authError of
                      Nothing  -> H.div_ [] []
                      Just err -> H.div_
                        [ HP.class_ "text-destructive text-sm"
                        ]
                        [ text err ]
                  , if m ^. mAuth . authLoading
                      then H.div_
                        [ HP.class_ "text-center text-muted-foreground text-sm"
                        ]
                        [ text "Loading..." ]
                      else H.button_
                        [ HP.class_ "btn w-full"
                        , style_ [("touch-action", "manipulation")]
                        ]
                        [ text "Sign Up" ]
                  ]
              ]
        , H.div_
            [ HP.class_ "text-center mt-4 text-sm text-muted-foreground"
            ]
            [ text "Already have an account? "
            , H.span_
                [ HP.class_ "text-foreground underline cursor-pointer"
                , SVG.onClick GotoSignIn
                ]
                [ text "Sign In" ]
            ]
        ]
    ]

-- | The sign-up page, for a player whose email link no longer works.
viewLinkExpired :: Model -> View Model Action
viewLinkExpired m =
  H.div_
    [ HP.class_ "flex-1 flex items-center justify-center w-full" ]
    [ H.div_
        [ HP.class_ "card p-6 w-full max-w-sm"
        , style_ [("margin-top", "4em")]
        ]
        [ H.h2_
            [ HP.class_ "text-xl font-bold mb-4 text-center" ]
            [ text "Your link has expired" ]
        , case m ^. mAuth . authMessage of
            Just msg -> H.p_
              [ HP.class_ "text-center font-medium", HP.role_ "status", style_ [("margin", "1.5rem 0")] ]
              [ text msg ]
            Nothing -> H.form_
              [ HP.class_ "flex flex-col gap-3"
              , H.onSubmit DoResendLink
              ]
              [ H.p_
                  [ HP.class_ "text-sm text-muted-foreground" ]
                  [ text "Links in our emails work once and last an hour. To confirm a new account, enter your address and we will send another." ]
              , H.input_
                  [ HP.class_ "input w-full"
                  , HP.type_ "email"
                  , HP.required_ True
                  , HP.defaultValue_ (m ^. mAuth . authEmail)
                  , HP.placeholder_ "Email"
                  , H.onInput SetAuthEmail
                  ]
              , case m ^. mAuth . authError of
                  Nothing  -> H.div_ [] []
                  Just err -> H.div_ [ HP.class_ "text-destructive text-sm" ] [ text err ]
              , H.button_
                  (HP.class_ "btn w-full" : [ HP.disabled_ | m ^. mAuth . authLoading ])
                  [ text (if m ^. mAuth . authLoading then "Sending..." else "Send a new link") ]
              ]
        , H.div_
            [ HP.class_ "text-center mt-4 text-sm text-muted-foreground" ]
            [ text "Already confirmed, or resetting a password? "
            , H.span_
                [ HP.class_ "text-foreground underline cursor-pointer"
                , style_ [("white-space", "nowrap")]
                , SVG.onClick GotoSignIn
                ]
                [ text "Sign In" ]
            ]
        ]
    ]

-- | Shown to a player who opened the link in the password email, which has
-- signed them in.
viewNewPassword :: Model -> View Model Action
viewNewPassword m =
  H.div_
    [ HP.class_ "flex-1 flex items-center justify-center w-full" ]
    [ H.div_
        [ HP.class_ "card p-6 w-full max-w-sm"
        , style_ [("margin-top", "4em")]
        ]
        [ H.h2_
            [ HP.class_ "text-xl font-bold mb-4 text-center" ]
            [ text "Choose a new password" ]
        , H.form_
            [ HP.class_ "flex flex-col gap-3"
            , H.onSubmit SubmitNewPassword
            ]
            [ H.input_
                [ HP.class_ "input w-full"
                , HP.type_ "password"
                , textProp "autocomplete" "new-password"
                , HP.required_ True
                , HP.placeholder_ "New password"
                , H.onInput SetAuthPassword
                ]
            , case m ^. mAuth . authError of
                Nothing  -> H.div_ [] []
                Just err -> H.div_ [ HP.class_ "text-destructive text-sm" ] [ text err ]
            , H.button_
                (HP.class_ "btn w-full" : [ HP.disabled_ | m ^. mAuth . authLoading ])
                [ text (if m ^. mAuth . authLoading then "Saving..." else "Save") ]
            ]
        , H.div_
            [ HP.class_ "text-center mt-4 text-sm text-muted-foreground" ]
            [ H.span_
                [ HP.class_ "text-foreground underline cursor-pointer"
                , SVG.onClick KeepOldPassword
                ]
                [ text "Keep the old one" ]
            ]
        ]
    ]

-- ---------------------------------------------------------------------------
-- Username Registration Gate
-- ---------------------------------------------------------------------------

viewUsernameGate :: Model -> View Model Action
viewUsernameGate m =
  H.div_
    [ HP.class_ "flex-1 flex items-center justify-center w-full"
    ]
    [ H.div_
        [ HP.class_ "card p-6 w-full max-w-sm"
        , style_ [("margin-top", "4em")]
        ]
        [ H.h2_
            [ HP.class_ "text-xl font-bold mb-4 text-center" ]
            [ text "Choose Your Username" ]
        , H.p_
            [ HP.class_ "text-sm text-muted-foreground mb-4 text-center" ]
            [ text "3-20 characters, letters, numbers, and underscores only." ]
        , H.form_
            [ HP.class_ "flex flex-col gap-3"
            , H.onSubmit SubmitUsername
            ]
            [ H.input_
                [ HP.class_ "input w-full text-center"
                , HP.type_ "text"
                , HP.required_ True
                , HP.defaultValue_ (mUsernameInput m)
                , HP.placeholder_ "username"
                , H.onInput SetUsernameInput
                ]
            , case m ^. mAuth . authError of
                Nothing  -> H.div_ [] []
                Just err -> H.div_
                  [ HP.class_ "text-destructive text-sm text-center" ]
                  [ text err ]
            , if m ^. mAuth . authLoading
                then H.button_
                  [ HP.class_ "btn w-full gap-2", HP.disabled_ ]
                  [ H.span_
                      [ HP.class_ "size-4 rounded-full border-2 animate-spin"
                      , style_ [("border-color", "currentColor"), ("border-top-color", "transparent")]
                      ]
                      []
                  , text "Saving..."
                  ]
                else H.button_
                  [ HP.class_ "btn w-full" ]
                  [ text "Continue" ]
            ]
        ]
    ]

-- | Shown when the signed-in player's profile could not be loaded.
viewProfileFailed :: Model -> View Model Action
viewProfileFailed m =
  H.div_
    [ HP.class_ "flex-1 flex items-center justify-center w-full" ]
    [ H.div_
        [ HP.class_ "card p-6 w-full max-w-sm"
        , style_ [("margin-top", "4em")]
        ]
        [ H.h2_
            [ HP.class_ "text-xl font-bold mb-4 text-center" ]
            [ text "Couldn't load your account" ]
        , H.p_
            [ HP.class_ "text-sm text-muted-foreground mb-4 text-center" ]
            [ text "Check your connection and try again." ]
        , H.button_
            (HP.class_ "btn w-full" : if mProfileRetrying m then [HP.disabled_] else [H.onClick RetryProfile])
            [ text (if mProfileRetrying m then "Loading..." else "Retry") ]
        ]
    ]
