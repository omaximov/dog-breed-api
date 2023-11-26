module Client.BreedList
  ( fetchBreeds
  ) where

import Prelude
import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Web
import Data.Argonaut (Json)
import Data.Argonaut as Argonaut
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Either as Either
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Data.String.NonEmpty as NonEmptyString
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff)
import Foreign.Object as FO
import Model.DogBreed (BreedName(..), DogBreed(..), DogBreeds(..), SubBreed(..))

fetchBreeds :: Aff DogBreeds
fetchBreeds = do
  resp <- Web.get ResponseFormat.json "https://dog.ceo/api/breeds/list/all"
  let
    breeds :: Maybe DogBreeds
    breeds = do
      json <- _.body <$> Either.hush resp
      decode json
  pure $ Maybe.fromMaybe (DogBreeds []) breeds

-- | A decoder is created here as a function,
-- | rather than with the Argonaut `decodeJson` typeclass
-- | because the json body returned from the `/breeds/list/all` API
-- | does not resemble the representation for `DogBreeds`.
-- | So this decoder is private with respect to that API
-- | to avoid coupling our model for `DogBreeds` with this particular API.
decode :: Json -> Maybe DogBreeds
decode json = do
  jsObject <- Argonaut.toObject json
  let
    parseSubBreeds breedName subBreeds = do
      nonEmptySubBreeds <- NonEmpty.fromArray $ Array.mapMaybe (map SubBreed <<< NonEmptyString.fromString) subBreeds
      nonEmptyBreedName <- NonEmptyString.fromString breedName
      pure
        { breed: BreedName nonEmptyBreedName
        , subBreeds: nonEmptySubBreeds
        }

    parseTuple :: Tuple String (Array String) -> Maybe DogBreed
    parseTuple (Tuple breed subBreeds) =
      Maybe.maybe
        (SingleBreed <<< BreedName <$> NonEmptyString.fromString breed)
        (Just <<< SubBreeds)
        (parseSubBreeds breed subBreeds)

    message :: Maybe (FO.Object (Array String))
    message = Either.hush $ Argonaut.getField jsObject "message"

    tuples :: Maybe (Array (Tuple String (Array String)))
    tuples = FO.toUnfoldable <$> message
  ts <- tuples
  pure $ DogBreeds $ Array.mapMaybe parseTuple ts
