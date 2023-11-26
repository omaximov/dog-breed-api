module Component.BreedList
  ( component
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..))
import Data.Newtype as Newtype
import Data.String.NonEmpty as NonEmptyString
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Model.DogBreed (BreedName, DogBreed(..), DogBreeds(..))

type State
  = { breeds :: DogBreeds }

data Action
  = SelectBreed BreedName
  | Receive DogBreeds

component ::
  forall q m.
  H.Component q DogBreeds BreedName m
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
      $ renderBreed
      <$> breeds
  where
  renderBreed (SingleBreed breedName) =
    HH.a
      [ HE.onClick \_ -> SelectBreed breedName
      ]
      [ HH.a [ HP.href "#" ] [ HH.text $ NonEmptyString.toString $ Newtype.unwrap breedName ]
      , HH.br_
      ]

  renderBreed (SubBreeds subBreeds) =
    HH.div_
      [ HH.a
          [ HE.onClick \_ -> SelectBreed subBreeds.breed, HP.title $ NonEmptyString.toString $ Newtype.unwrap subBreeds.breed, HP.href "#" ]
          [ HH.text $ NonEmptyString.toString $ Newtype.unwrap subBreeds.breed ]
      , HH.br_
      , HH.ul_ $ NonEmptyArray.toArray $ subBreeds.subBreeds <#> HH.li_ <<< Array.singleton <<< HH.text <<< NonEmptyString.toString <<< Newtype.unwrap
      ]

handleAction ::
  forall cs m.
  Action ->
  H.HalogenM State Action cs BreedName m Unit
handleAction = case _ of
  SelectBreed masterBreed -> H.raise masterBreed
  Receive dogBreeds -> H.put { breeds: dogBreeds }
