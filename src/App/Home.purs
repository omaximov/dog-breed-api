module App.Home
  ( component
  , getBreedImage
  ) where

import Prelude
import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Web
import App.BreedDetails as BreedDetails
import App.BreedList as BreedList
import Data.Argonaut (Json)
import Data.Argonaut as Argonaut
import Data.Array as Array
import Data.Bifunctor as Bifunctor
import Data.Either (Either)
import Data.Either as Either
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Data.String.NonEmpty (NonEmptyString)
import Data.String.NonEmpty as NonEmptyString
import Data.Tuple (Tuple)
import Debug as Debug
import Effect.Aff.Class (class MonadAff)
import Effect.Console as Console
import Foreign.Object as FO
import Halogen as H
import Halogen.HTML as HH
import Model.DogBreed (DogBreeds(..), DogBreed, FetchBreed, MasterBreed, unwrapMasterBreed)
import Model.DogBreed as DogBreed
import Type.Proxy (Proxy(..))

-- A component that switches between the selectable list of breeds
-- and detailed views of the breed
type State
  = { breeds :: DogBreeds
    , loadedBreedImages :: Map MasterBreed (Array NonEmptyString)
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
  = ClickBreed MasterBreed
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
          ClickBreed
      ]
  DetailView mb ->
    let
      input :: Array NonEmptyString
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
  ClickBreed breed -> do
    cachedImages <- H.gets _.loadedBreedImages
    breedImages <-
      Maybe.maybe
        (getBreedImage breed)
        pure
        (Map.lookup breed cachedImages)
    H.modify_ \state ->
      state
        { applicationMode = DetailView breed
        , loadedBreedImages = Map.insertWith (<>) breed breedImages state.loadedBreedImages
        }
  ReturnToList -> H.modify_ _ { applicationMode = ListView }
  Initialize -> do
    breeds <- fetchBreeds
    H.modify_ \s -> s { breeds = breeds }

fetchBreeds :: forall m. MonadAff m => m (DogBreeds)
fetchBreeds = do
  resp <- H.liftAff $ Web.get ResponseFormat.json "https://dog.ceo/api/breeds/list/all"
  let
    breeds :: Maybe DogBreeds
    breeds = do
      json <- _.body <$> Either.hush resp
      Either.hush $ Argonaut.decodeJson json
  pure $ Maybe.fromMaybe (DogBreeds []) breeds

getBreedImage :: forall m. MonadAff m => MasterBreed -> m (Array NonEmptyString)
getBreedImage breedName =
  let
    imagesURL = "https://dog.ceo/api/breed/" <> (NonEmptyString.toString $ unwrapMasterBreed breedName) <> "/images"
  in
    do
      resp <- H.liftAff $ Web.get ResponseFormat.json imagesURL
      let
        imageUrls :: Maybe (Array NonEmptyString)
        imageUrls = do
          js <- map _.body $ Either.hush resp
          Either.hush $ Argonaut.decodeJson js
      pure $ Maybe.fromMaybe [] imageUrls
