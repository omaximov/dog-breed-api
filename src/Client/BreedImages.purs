module Client.BreedImages where

import Prelude
import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Web
import Data.Argonaut as Argonaut
import Data.Either as Either
import Data.Maybe (Maybe)
import Data.Maybe as Maybe
import Data.String.NonEmpty (NonEmptyString)
import Data.String.NonEmpty as NonEmptyString
import Effect.Aff (Aff)
import Model.DogBreed (MasterBreed, unwrapMasterBreed)
import Model.DogImage (DogImage(..))

getBreedImages :: MasterBreed -> Aff (Array DogImage)
getBreedImages breedName =
  let
    imagesURL = "https://dog.ceo/api/breed/" <> (NonEmptyString.toString $ unwrapMasterBreed breedName) <> "/images"
  in
    do
      resp <- Web.get ResponseFormat.json imagesURL
      let
        imageUrls :: Maybe ({ message :: Array NonEmptyString })
        imageUrls = do
          js <- map _.body $ Either.hush resp
          Either.hush $ Argonaut.decodeJson js
      pure
        $ Maybe.maybe
            []
            (\{ message } -> map DogImage message)
            imageUrls
