-- | Buttons that move through a recorded run: Play, Back, and Next.
module Playback (Player, addPlayback, play) where

import Prelude

import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Page (Button, Stepper, Timer, addButton, cancel, onChosen, schedule, selectStep, selectedStep, setLabel, stepCount)

-- | A stepper with its Play button, and the next automatic step while it plays.
type Player = { stepper :: Stepper, button :: Button, pending :: Ref (Maybe Timer) }

-- | How long each step stays, in milliseconds. This leaves time to read the caption.
pace :: Int
pace = 2200

-- | Add the buttons to a stepper.
addPlayback :: Stepper -> Effect Player
addPlayback stepper = do
  pending <- Ref.new Nothing
  -- The button's action needs the player, which contains the button.
  self <- Ref.new Nothing
  button <- addButton stepper "Play" (Ref.read self >>= flip for_ toggle)
  let player = { stepper, button, pending }
  Ref.write (Just player) self
  void $ addButton stepper "Back" (stop player *> move player (-1))
  void $ addButton stepper "Next" (stop player *> move player 1)
  onChosen stepper (stop player)
  pure player

toggle :: Player -> Effect Unit
toggle player = do
  playing <- isJust <$> Ref.read player.pending
  if playing then stop player else play player

-- | Play from the current step, or from the start if the run has ended.
play :: Player -> Effect Unit
play player = do
  stop player
  setLabel player.button "Pause"
  atEnd <- isAtEnd player
  if atEnd then selectStep player.stepper 0 else move player 1
  continue player

-- | Schedule the next step, unless this is the last one.
continue :: Player -> Effect Unit
continue player = do
  atEnd <- isAtEnd player
  if atEnd then stop player
  else do
    timer <- schedule pace (move player 1 *> continue player)
    Ref.write (Just timer) player.pending

stop :: Player -> Effect Unit
stop player = do
  pending <- Ref.read player.pending
  for_ pending cancel
  Ref.write Nothing player.pending
  setLabel player.button "Play"

-- | Move by some steps, but not beyond either end.
move :: Player -> Int -> Effect Unit
move player distance = do
  current <- selectedStep player.stepper
  count <- stepCount player.stepper
  selectStep player.stepper (clamp 0 (count - 1) (current + distance))

isAtEnd :: Player -> Effect Boolean
isAtEnd player = do
  current <- selectedStep player.stepper
  count <- stepCount player.stepper
  pure (current >= count - 1)
