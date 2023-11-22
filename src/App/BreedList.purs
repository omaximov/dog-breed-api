module App.BreedList
  ( component
  ) where

import Prelude
import Data.Maybe (Maybe(..))
import Data.String.NonEmpty as NonEmptyString
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Model.DogBreed (DogBreed(..), DogBreeds(..), MasterBreed, SubBreedRecord)
import Model.DogBreed as DogBreed

type State
  = { breeds :: DogBreeds }

data Action
  = SelectBreed MasterBreed
  | Receive DogBreeds

component ::
  forall q m.
  H.Component q DogBreeds MasterBreed m
component =
  H.mkComponent
    { initialState: \i -> { breeds: i }
    , render
    , eval: H.mkEval H.defaultEval { handleAction = handleAction, receive = Just <<< Receive }
    }

render :: forall cs m. State -> H.ComponentHTML Action cs m
render state =
  let
    (DogBreeds breeds) = state.breeds
  in
    HH.div_
      $ breeds
      <#> renderBreed
  where
  renderBreed (SingleBreed breedName) =
    HH.a
      [ HE.onClick \_ -> SelectBreed breedName ]
      [ HH.text $ NonEmptyString.toString $ DogBreed.unwrapMasterBreed breedName
      ]

  renderBreed (SubBreeds subBreeds) =
    HH.a
      [ HE.onClick \_ -> SelectBreed subBreeds.breed ]
      [ HH.text $ NonEmptyString.toString $ DogBreed.unwrapMasterBreed subBreeds.breed ]

handleAction ::
  forall cs m.
  Action ->
  H.HalogenM State Action cs MasterBreed m Unit
handleAction = case _ of
  SelectBreed masterBreed -> H.raise masterBreed
  Receive dogBreeds -> H.put { breeds: dogBreeds }
