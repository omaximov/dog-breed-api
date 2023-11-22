module Model.DogBreed
  ( DogBreed(..)
  , DogBreeds(..)
  , FetchBreed
  , MasterBreed
  , SubBreed
  , SubBreedRecord
  , unwrapMasterBreed
  , unwrapSubBreed
  )
  where

import Prelude

import Data.Argonaut (class DecodeJson)
import Data.Argonaut as Argonaut
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmpty
import Data.Either (Either(..))
import Data.Either as Either
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Data.String.NonEmpty (NonEmptyString)
import Data.String.NonEmpty as NonEmptyString
import Data.Tuple (Tuple(..))
import Debug as Debug
import Foreign.Object as FO

data DogBreed
  = SingleBreed MasterBreed
  | SubBreeds SubBreedRecord

newtype DogBreeds
  = DogBreeds (Array DogBreed)

instance DecodeJson DogBreeds where
  decodeJson json = do
    jsObject <-  Either.note (Argonaut.TypeMismatch "Object") (Argonaut.toObject json)
    let
      parseTuple :: Tuple String (Array String) -> Maybe DogBreed
      parseTuple (Tuple breed subBreeds) =
        Maybe.maybe
          (SingleBreed <<< MasterBreed <$> NonEmptyString.fromString breed)
          (Just <<< SubBreeds)
          (parseSubBreeds breed subBreeds)

      parseSubBreeds :: String -> Array String -> Maybe SubBreedRecord
      parseSubBreeds breedName subBreeds = do
        nonEmptySubBreeds <- NonEmpty.fromArray $ Array.mapMaybe (map SubBreed <<< NonEmptyString.fromString) subBreeds
        nonEmptyBreedName <- NonEmptyString.fromString breedName
        pure
          { breed: MasterBreed nonEmptyBreedName
          , subBreeds: nonEmptySubBreeds
          }
      message :: Either Argonaut.JsonDecodeError (FO.Object (Array String))
      message = Argonaut.getField jsObject "message"
      tuples :: Either Argonaut.JsonDecodeError (Array (Tuple String (Array String)))
      tuples = FO.toUnfoldable <$> message
    ts <- tuples
    pure $ DogBreeds $ Array.mapMaybe parseTuple ts


type SubBreedRecord
  = { breed :: MasterBreed
    , subBreeds :: NonEmptyArray SubBreed
    }

newtype MasterBreed
  = MasterBreed NonEmptyString

derive instance eqMasterBreed :: Eq MasterBreed

derive instance ordMasterBreed :: Ord MasterBreed

newtype SubBreed
  = SubBreed NonEmptyString

type FetchBreed
  = { message :: Map String (Array String)
    }

unwrapMasterBreed :: MasterBreed -> NonEmptyString
unwrapMasterBreed (MasterBreed s) = s

unwrapSubBreed :: SubBreed -> NonEmptyString
unwrapSubBreed (SubBreed s) = s

