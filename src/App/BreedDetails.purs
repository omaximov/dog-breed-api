module App.BreedDetails
  ( Action(..)
  , Output(..)
  , State
  , component
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Offset (Offset)
import Data.Offset as Offset
import Data.String.NonEmpty as NonEmptyString
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Model.DogImage (DogImage(..))

--A more robust implementation may use some kind of refinement
-- type to prevent this from being a negative value.
type State
  = { breedImages :: Array DogImage
    , offset :: Offset
    }

data Action
  = NextPage
  | PrevPage
  | RaiseOutput Output
  | Receive (Array DogImage)

data Output
  = ReturnToList

component ::
  forall q m.
  H.Component q (Array DogImage) Output m
component =
  H.mkComponent
    { initialState: { breedImages: _, offset: zero }
    , render
    , eval:
        H.mkEval
          H.defaultEval
            { receive = Just <<< Receive
            , handleAction = handleAction
            }
    }

render ::
  forall m cs.
  State ->
  H.ComponentHTML Action cs m
render state =
  let
    returnButton =
      HH.button
        [ HE.onClick \_ -> RaiseOutput ReturnToList ]
        [ HH.text "Return to list" ]

    navigationButtons =
      [ HH.button [ HE.onClick \_ -> PrevPage, HP.disabled $ firstPage state.offset ] [ HH.text "previous 20 dogs" ]
      , HH.button
          [ HE.onClick \_ -> NextPage
          , HP.disabled $ not canSeeMore state.offset $ Array.length state.breedImages
          ]
          [ HH.text "next 20 dogs" ]
      ]

    { start, end } = toIndices state.offset

    imgs = do
      DogImage url <-
        Array.slice
          start
          end
          state.breedImages
      [ HH.img [ HP.src $ NonEmptyString.toString url ], HH.br_ ]
  in
    HH.div_
      $ [ HH.text $ "total: " <> (show $ Array.length state.breedImages), HH.br_ ]
      <> navigationButtons
      <> [ returnButton, HH.br_ ]
      <> imgs

handleAction ::
  forall cs m.
  Action ->
  H.HalogenM State Action cs Output m Unit
handleAction = case _ of
  RaiseOutput output -> H.raise output
  NextPage -> do
    state <- H.get
    if canSeeMore state.offset $ Array.length state.breedImages then
      H.modify_ \s -> s { offset = Offset.increment s.offset }
    else
      pure unit
  PrevPage -> do
    offset <- H.gets _.offset
    if offset >= one then H.modify_ \s -> s { offset = Offset.decrement s.offset } else pure unit
  Receive breedImages -> H.modify_ \s -> s { offset = zero, breedImages = breedImages }

firstPage :: Offset -> Boolean
firstPage = eq zero

canSeeMore :: Offset -> Int -> Boolean
canSeeMore offset imageCount =
  let
    { end } = Offset.toIndices offset 20
  in
    end < imageCount

toIndices :: Offset -> { start :: Int, end :: Int }
toIndices = flip Offset.toIndices 20
