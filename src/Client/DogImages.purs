module Client.DogImages
  ( getDogImages
  ) where

import Prelude
import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Web
import Data.Argonaut as Argonaut
import Data.Either as Either
import Data.Maybe (Maybe)
import Data.Maybe as Maybe
import Data.Newtype as Newtype
import Data.String.NonEmpty (NonEmptyString)
import Data.String.NonEmpty as NonEmptyString
import Effect.Aff (Aff)
import Model.DogBreed (BreedName)
import Model.DogImage (DogImage(..))

getDogImages :: BreedName -> Aff (Array DogImage)
getDogImages breedName =
  let
    imagesURL = "https://dog.ceo/api/breed/" <> (NonEmptyString.toString $ Newtype.unwrap breedName) <> "/images"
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
