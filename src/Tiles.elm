module Tiles exposing (NoPassableTile(..), Tiles, get, getAdjacentNeighbors, getAdjacentNeighborsUnshuffled, getAdjacentPassableNeighbors, getNeighbor, isPassable, noPassableTileToString, possiblyDisconnectedTilesGen, set, toArray)

import Array exposing (Array)
import Game exposing (Shake, SpriteIndex(..))
import LevelGrid exposing (DeltaX(..), DeltaY(..), Positioned, XPos(..), YPos(..), inBounds, moveX, moveY, tileCount, toXYPos)
import PerTile.Dense exposing (Dense)
import Pixel.Pixel exposing (Located)
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))
import Ports
import Random exposing (Generator, Seed)
import Randomness exposing (probability, shuffle)
import Tile exposing (Kind(..), Tile)


type alias Tiles =
    Dense Tile


toArray : Tiles -> Array Tile
toArray =
    PerTile.Dense.toArray


get : Tiles -> Positioned a -> Tile
get tiles xy =
    PerTile.Dense.get tiles xy
        |> Maybe.withDefault (Tile.wall xy)


set : Tile -> Tiles -> Tiles
set tile tiles =
    PerTile.Dense.set tile tile tiles


isPassable : Tiles -> Positioned a -> Bool
isPassable tiles at =
    get tiles at |> Tile.isPassable


getNeighbor : Tiles -> Positioned a -> ( DeltaX, DeltaY ) -> Tile
getNeighbor tiles { xPos, yPos } ( dx, dy ) =
    get tiles { xPos = moveX dx xPos, yPos = moveY dy yPos }


possiblyDisconnectedTilesGen : Generator ( Tiles, Int )
possiblyDisconnectedTilesGen =
    let
        isWallArrayGen : Generator (Array Bool)
        isWallArrayGen =
            Random.map
                (\x -> x < 0.3)
                probability
                |> Random.list tileCount
                |> Random.map Array.fromList
                |> Random.map (Array.indexedMap (\i bool -> bool || not (toXYPos i |> inBounds)))

        toTile index isWall =
            let
                xy =
                    toXYPos index
            in
            if isWall then
                Tile.wall xy

            else
                Tile.floor xy

        toTiles : Array Bool -> Tiles
        toTiles =
            Array.indexedMap toTile
                >> PerTile.Dense.fromArray (Tile.wall (toXYPos 0))

        toPassableCount : Array Bool -> Int
        toPassableCount =
            Array.foldl
                (\isWall count ->
                    if isWall then
                        count

                    else
                        count + 1
                )
                0
    in
    Random.map (\bools -> ( toTiles bools, toPassableCount bools )) isWallArrayGen


getAdjacentNeighbors : Tiles -> Positioned a -> Generator (List Tile)
getAdjacentNeighbors tiles positioned =
    getAdjacentNeighborsUnshuffled tiles positioned
        |> shuffle


getAdjacentNeighborsUnshuffled : Tiles -> Positioned a -> List Tile
getAdjacentNeighborsUnshuffled tiles positioned =
    let
        gn =
            getNeighbor tiles positioned
    in
    [ gn ( DX0, DYm1 )
    , gn ( DX0, DY1 )
    , gn ( DXm1, DY0 )
    , gn ( DX1, DY0 )
    ]


getAdjacentPassableNeighbors : Tiles -> Positioned a -> Generator (List Tile)
getAdjacentPassableNeighbors tiles located =
    getAdjacentNeighbors tiles located
        |> Random.map (List.filter Tile.isPassable)


type NoPassableTile
    = NoPassableTile


noPassableTileToString : NoPassableTile -> String
noPassableTileToString _ =
    "get random passable tile"


type alias StateSubset a =
    { a
        | player : Positioned {}
        , tiles : Tiles
        , seed : Seed
        , shake : Shake
    }


isNothing : Maybe a -> Bool
isNothing maybe =
    case maybe of
        Just _ ->
            False

        Nothing ->
            True
