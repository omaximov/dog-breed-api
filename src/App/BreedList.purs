module App.BreedList
  ( component
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..))
import Data.String.NonEmpty as NonEmptyString
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Model.DogBreed (DogBreed(..), DogBreeds(..), MasterBreed)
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
    { initialState: { breeds: _ }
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
      [ HE.onClick \_ -> SelectBreed breedName
      ]
      [ HH.button_ [ HH.text $ NonEmptyString.toString $ DogBreed.unwrapMasterBreed breedName ]
      , HH.br_
      ]

  renderBreed (SubBreeds subBreeds) =
    HH.div_
      [ HH.a
          [ HE.onClick \_ -> SelectBreed subBreeds.breed, HP.title $ NonEmptyString.toString $ DogBreed.unwrapMasterBreed subBreeds.breed ]
          [ HH.text $ NonEmptyString.toString $ DogBreed.unwrapMasterBreed subBreeds.breed ]
      , HH.br_
      , HH.ul_ $ NonEmptyArray.toArray $ subBreeds.subBreeds <#> HH.li_ <<< Array.singleton <<< HH.text <<< NonEmptyString.toString <<< DogBreed.unwrapSubBreed
      ]

handleAction ::
  forall cs m.
  Action ->
  H.HalogenM State Action cs MasterBreed m Unit
handleAction = case _ of
  SelectBreed masterBreed -> H.raise masterBreed
  Receive dogBreeds -> H.put { breeds: dogBreeds }
