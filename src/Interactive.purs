-- | The script of the lesson page. It is bundled into `docs/lesson.js`:
-- |
-- | ```bash
-- | spago bundle
-- | ```
module Interactive (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Traversable (traverse_)
import Effect (Effect)
import Effect.Ref as Ref
import Laboratory (controls, question, verdict)
import Markup (element, text, (:=))
import Page (onClick, onSelect, render, steppersIn)
import Playback (addPlayback, play)
import Programs (DataType(..), Experiment, Given(..), Use(..), allGivens, allTypes, allUses, experiment)
import Run (runProgram)

main :: Effect Unit
main = do
  steppersIn "main" >>= traverse_ addPlayback
  startLaboratory

-- | The experiment to begin with. Its answer surprises many people.
firstExperiment :: Experiment
firstExperiment = { dataType: StrictField, given: UndefinedField, use: FirstElement }

startLaboratory :: Effect Unit
startLaboratory = do
  chosen <- Ref.new firstExperiment
  render "#laboratory"
    [ controls firstExperiment
    , element "div" [ "id" := "question" ] [ text " " ]
    , element "div" [ "id" := "result" ] [ text " " ]
    ]
  let
    -- Change one choice, and ask again.
    choose :: forall a. Array a -> (a -> Experiment -> Experiment) -> Int -> Effect Unit
    choose options change position = for_ (Array.index options position) \option -> do
      Ref.modify_ (change option) chosen
      Ref.read chosen >>= ask
  onSelect "#type" (choose allTypes \dataType -> _ { dataType = dataType })
  onSelect "#given" (choose allGivens \given -> _ { given = given })
  onSelect "#use" (choose allUses \use -> _ { use = use })
  ask firstExperiment

-- | Run an experiment, ask what it will do, and show the recording after an answer.
ask :: Experiment -> Effect Unit
ask chosen = do
  run <- runProgram (experiment chosen)
  render "#question" (question run)
  render "#result" []
  onClick ".prediction" \predicted -> do
    render "#result" (verdict predicted run)
    steppersIn "#result" >>= traverse_ (addPlayback >=> play)
