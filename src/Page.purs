-- | The few things that the interactive page needs from the browser. All of them are
-- | implemented in `Page.js`, and none of them makes any decisions.
module Page
  ( Button
  , Stepper
  , Timer
  , addButton
  , cancel
  , onChosen
  , onClick
  , onSelect
  , render
  , schedule
  , selectStep
  , selectedStep
  , setLabel
  , stepCount
  , steppersIn
  ) where

import Prelude

import Effect (Effect)
import Markup (Markup)
import Markup as Markup

-- | A recorded run on the page, made by the module `Stepper`.
foreign import data Stepper :: Type

foreign import data Button :: Type

-- | An action that is scheduled for later.
foreign import data Timer :: Type

-- | All steppers inside the element that a CSS selector finds.
foreign import steppersIn :: String -> Effect (Array Stepper)

foreign import stepCount :: Stepper -> Effect Int

-- | The chosen step, counted from zero.
foreign import selectedStep :: Stepper -> Effect Int

-- | Choose a step, and scroll its timeline so that the step can be seen.
foreign import selectStep :: Stepper -> Int -> Effect Unit

-- | React when the reader chooses a step. `selectStep` does not cause this.
foreign import onChosen :: Stepper -> Effect Unit -> Effect Unit

-- | Add a button after the steps.
foreign import addButton :: Stepper -> String -> Effect Unit -> Effect Button

foreign import setLabel :: Button -> String -> Effect Unit

-- | Run an action after some milliseconds.
foreign import schedule :: Int -> Effect Unit -> Effect Timer

foreign import cancel :: Timer -> Effect Unit

foreign import replaceContent :: String -> String -> Effect Unit

-- | Replace the content of the element that a CSS selector finds.
render :: String -> Array Markup -> Effect Unit
render selector = replaceContent selector <<< Markup.renderAll

-- | React to a click on any element that a CSS selector finds. The action receives
-- | the element's position among them.
foreign import onClick :: String -> (Int -> Effect Unit) -> Effect Unit

-- | React when the reader changes a drop-down list. The action receives the position
-- | of the chosen option.
foreign import onSelect :: String -> (Int -> Effect Unit) -> Effect Unit
