module App.Home
  ( component
  ) where

import Prelude
import App.BreedDetails as BreedDetails
import App.BreedList as BreedList
import Client.BreedImages as Client.BreedImages
import Client.BreedList as Client.BreedList
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Model.DogBreed (DogBreeds(..), MasterBreed)
import Model.DogImage (DogImage)
import Type.Proxy (Proxy(..))

-- A component that switches between the selectable list of breeds
-- and detailed views of the breed
type State
  = { breeds :: DogBreeds
    , loadedBreedImages :: Map MasterBreed (Array DogImage)
    , applicationMode :: ApplicationMode
    }

data ApplicationMode
  = DetailView MasterBreed
  | ListView

type Slots
  = ( details :: forall q. H.Slot q BreedDetails.Output Unit
    , list :: forall q. H.Slot q MasterBreed Unit
    )

data Action
  = SelectBreed MasterBreed
  | ReturnToList
  | Initialize

_details = Proxy :: Proxy "details"

_list = Proxy :: Proxy "list"

component ::
  forall q m.
  MonadAff m =>
  H.Component q Unit Void m
component =
  H.mkComponent
    { initialState: \_ -> { breeds: DogBreeds [], loadedBreedImages: Map.empty, applicationMode: ListView }
    , render
    , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
    }

render ::
  forall m.
  MonadAff m =>
  State ->
  H.ComponentHTML Action Slots m
render state = case state.applicationMode of
  ListView ->
    HH.div_
      [ HH.slot
          _list
          unit
          BreedList.component
          state.breeds
          SelectBreed
      ]
  DetailView mb ->
    let
      input :: Array DogImage
      input = Maybe.fromMaybe [] $ Map.lookup mb state.loadedBreedImages
    in
      HH.div_
        [ HH.slot
            _details
            unit
            BreedDetails.component
            input
            (\_ -> ReturnToList)
        ]

handleAction ::
  forall cs o m.
  MonadAff m =>
  Action ->
  H.HalogenM State Action cs o m Unit
handleAction = case _ of
  SelectBreed breed -> do
    cachedImages <- H.gets _.loadedBreedImages
    breedImages <-
      if Map.member breed cachedImages then
        pure cachedImages
      else do
        images <- H.liftAff $ Client.BreedImages.getBreedImages breed
        pure $ Map.insert breed images cachedImages
    H.modify_ \state ->
      state
        { applicationMode = DetailView breed
        , loadedBreedImages = breedImages
        }
  ReturnToList -> H.modify_ _ { applicationMode = ListView }
  Initialize -> do
    (DogBreeds dogBreeds) <- H.gets _.breeds
    if Array.null dogBreeds then do
      breeds <- H.liftAff Client.BreedList.fetchBreeds
      H.modify_ \s -> s { breeds = breeds }
    else
      pure unit
