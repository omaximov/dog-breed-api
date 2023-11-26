module Data.Offset
  ( Offset
  , decrement
  , increment
  , toIndices
  , unwrap
  ) where

import Prelude

-- | An type useful for tracking pagination.
-- | A more robust implementation might use some kind of non-negative
-- | type-level machinery.
-- | The constructor is hidden, so in order to create an `Offset` value
-- | you can use Semiring's `zero` or `one`
newtype Offset
  = Offset Int

derive instance eqOffset :: Eq Offset

derive instance ordOffset :: Ord Offset

derive newtype instance semiringOffset :: Semiring Offset

increment :: Offset -> Offset
increment = add one

-- | If the `Offset` is already 0, this will leave it at 0.
decrement :: Offset -> Offset
decrement offset = if offset <= one then zero else Offset $ (unwrap offset) - 1

-- | Computes the starting and ending indices of a paginated
-- | sub-collection, given the size of the page. 0-indexed.
-- | For example:
-- | if you are on the 2nd page of a collection, and showing 30 items at a time,
-- | `toIndices (Offset 1) 30 == {start: 30, end: 59}`
toIndices :: Offset -> Int -> { start :: Int, end :: Int }
toIndices (Offset offset) quantity =
  { start: offset * quantity
  , end: (offset + 1) * quantity - 1
  }

unwrap :: Offset -> Int
unwrap (Offset offset) = offset
