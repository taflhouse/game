module App.Tutorial.Action (TutorialAction(..)) where

import Miso.String (MisoString)

import Tafl.Board (Coords, MoveAction)
import Tafl.Rules (BoardVariant)

data TutorialAction
  = TutorialMount
  | TutorialUnmount
  | TCellClicked Coords
  | TNextStep
  | TBackStep
  | TAdvanceAfterDelay
  | TAutoResponseExec MoveAction
  | TAutoResponseDone
  | TSelectLesson MisoString
  | TBackToLessons
  | TPlayBoard BoardVariant
  | TDismissCongrats
  | TPoofsDone
  | TLoadProgress [MisoString]
  | TAutoAdvanceTick MisoString Int
  | TTogglePause
