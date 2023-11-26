module Model.DogBreed
  ( BreedName(..)
  , DogBreed(..)
  , DogBreeds(..)
  , SubBreed(..)
  )
  where

import Prelude

import Data.Array.NonEmpty (NonEmptyArray)
import Data.Newtype (class Newtype)
import Data.String.NonEmpty (NonEmptyString)

data DogBreed
  = SingleBreed BreedName
  | SubBreeds 
      { breed :: BreedName
      , subBreeds :: NonEmptyArray SubBreed
      }

newtype DogBreeds
  = DogBreeds (Array DogBreed)


newtype BreedName
  = BreedName NonEmptyString

derive instance eqMasterBreed :: Eq BreedName
derive instance ordMasterBreed :: Ord BreedName
derive instance newtypeMasterBreed :: Newtype BreedName _
newtype SubBreed
  = SubBreed NonEmptyString

derive instance Newtype SubBreed _