module Model.DogImage where

import Data.String.NonEmpty (NonEmptyString)

newtype DogImage
  = DogImage NonEmptyString
