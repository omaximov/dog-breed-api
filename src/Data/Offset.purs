module Data.Offset
  ( Offset
  , decrement
  , increment
  , toIndices
  ) where

import Prelude

-- | An integer wrapper for tracking pagination.
-- | A more robust implementation might use some kind of Non-negative
-- | type-level machinery.
-- | Thi
newtype Offset
  = Offset Int

derive instance eqOffset :: Eq Offset

derive instance ordOffset :: Ord Offset

derive newtype instance semiringOffset :: Semiring Offset

increment :: Offset -> Offset
increment (Offset offset) = Offset (offset + 1)

decrement :: Offset -> Offset
decrement (Offset offset) = if offset <= 1 then Offset 0 else Offset $ offset - 1

-- | Computes the starting and ending indices of a paginated
-- | sub-collection, given the size of the page. 0-indexed.
-- |  For example
-- | if you are on the 2nd page of a collection, and showing 30 items at a time,
-- | `toIndices (Offset 1) 30 == {start: 30, end: 59}`
toIndices :: Offset -> Int -> { start :: Int, end :: Int }
toIndices (Offset offset) quantity =
  { start: offset * quantity
  , end: (offset + 1) * quantity - 1
  }
