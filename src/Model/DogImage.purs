module Model.DogImage
  ( DogImage(..)
  ) where

import Prelude
import Data.Newtype (class Newtype)
import Data.String.NonEmpty (NonEmptyString)

newtype DogImage
  = DogImage NonEmptyString

derive newtype instance eqBreedImage :: Eq DogImage

derive instance newtypeDogImage :: Newtype DogImage _
