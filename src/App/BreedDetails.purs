module App.BreedDetails
  ( Action(..)
  , Output(..)
  , State
  , URL
  , component
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.NonEmpty (NonEmptyString)
import Data.String.NonEmpty as NonEmptyString
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

type URL
  = NonEmptyString

type State
  = { breedImages :: Array URL
    , offset :: Int
    }

data Action
  = NextPage
  | PrevPage
  | RaiseOutput Output
  | ResetOffset

data Output
  = ReturnToList

component ::
  forall q m.
  H.Component q (Array URL) Output m
component =
  H.mkComponent
    { initialState: { breedImages: _, offset: 0 }
    , render
    , eval:
        H.mkEval
          H.defaultEval
            { receive = \_ -> Just ResetOffset
            , handleAction = handleAction
            }
    }

render ::
  forall m cs.
  State ->
  H.ComponentHTML Action cs m
render state =
  let
    imageURLs =
      Array.slice
        (state.offset * 20)
        ((state.offset + 1) * 20 - 1)
        state.breedImages

    imgs = (\url -> HH.img [ HP.src $ NonEmptyString.toString url ]) <$> imageURLs
  in
    HH.div_ $ [ HH.text $ "total: " <> (show $ Array.length state.breedImages) ] <> imgs

handleAction ::
  forall cs m.
  Action ->
  H.HalogenM State Action cs Output m Unit
handleAction = case _ of
  RaiseOutput output -> H.raise output
  NextPage -> do
    state <- H.get
    if 20 * state.offset > Array.length state.breedImages then
      pure unit
    else
      H.modify_ \s -> s { offset = s.offset + 1 }
  PrevPage -> do
    state <- H.get
    if state.offset < 1 then pure unit else H.modify_ \s -> s { offset = s.offset - 1 }
  ResetOffset -> H.modify_ \s -> s { offset = 0 }
