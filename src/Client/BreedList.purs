module Client.BreedList
  ( fetchBreeds
  ) where

import Prelude
import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Web
import Data.Argonaut as Argonaut
import Data.Either as Either
import Data.Maybe (Maybe)
import Data.Maybe as Maybe
import Effect.Aff (Aff)
import Model.DogBreed (DogBreeds(..))

fetchBreeds :: Aff DogBreeds
fetchBreeds = do
  resp <- Web.get ResponseFormat.json "https://dog.ceo/api/breeds/list/all"
  let
    breeds :: Maybe DogBreeds
    breeds = do
      json <- _.body <$> Either.hush resp
      Either.hush $ Argonaut.decodeJson json
  pure $ Maybe.fromMaybe (DogBreeds []) breeds
