module PerTile.Dense exposing (Dense, fromArray, get, set, toArray)

import Array exposing (Array)
import Game exposing (Shake, SpriteIndex(..))
import LevelGrid exposing (DeltaX(..), DeltaY(..), Position, Positioned, XPos(..), YPos(..), moveX, moveY, tilesPerSide, toIndex)
import Pixel.Pixel exposing (Located)
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))
import Ports
import Random exposing (Generator, Seed)
import Randomness exposing (probability, shuffle)
import Tile exposing (Kind(..), Tile)


type Dense a
    = Dense (Array a)



{- The array is expected to be exactly LevelGrid.tileCount long. The
   default is used to fill in elements in the case that the passed array is
   too short. If the array is too long, then elements are discarded
-}


fromArray : a -> Array a -> Dense a
fromArray default array =
    LevelGrid.foldXY
        (\xy acc ->
            toIndex xy
                |> Maybe.map
                    (\i ->
                        Array.set i
                            (Array.get i array
                                |> Maybe.withDefault default
                            )
                            acc
                    )
                |> Maybe.withDefault acc
        )
        (Array.repeat LevelGrid.tileCount default)
        |> Dense


toArray : Dense a -> Array a
toArray tiles =
    case tiles of
        Dense ts ->
            ts


get : Dense element -> Positioned ignored -> Maybe element
get dense xy =
    case dense of
        Dense elements ->
            toIndex xy
                |> Maybe.andThen (\i -> Array.get i elements)


set : Positioned ignored -> element -> Dense element -> Dense element
set position new_element dense =
    case toIndex position of
        Just i ->
            case dense of
                Dense elements ->
                    Dense <|
                        Array.set
                            i
                            new_element
                            elements

        Nothing ->
            dense
