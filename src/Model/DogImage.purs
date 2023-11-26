module Model.DogImage
  ( BreedImages(..)
  , DogImage(..)
  ) where

import Prelude
import Data.String.NonEmpty (NonEmptyString)
import Model.DogBreed (MasterBreed)

newtype DogImage
  = DogImage NonEmptyString

derive newtype instance eqBreedImage :: Eq DogImage

newtype BreedImages
  = BreedImages
  { breed :: MasterBreed, images :: Array DogImage
  }

derive instance eqBreedImages :: Eq BreedImages

instance Ord BreedImages where
  compare (BreedImages x) (BreedImages y) =
    compare x.breed y.breed
