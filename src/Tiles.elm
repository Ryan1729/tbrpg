module Tiles exposing (NoPassableTile(..), Tiles, foldXY, get, getAdjacentNeighbors, getAdjacentNeighborsUnshuffled, getAdjacentPassableNeighbors, getNeighbor, inBounds, noPassableTileToString, possiblyDisconnectedTilesGen, replace, set, toArray, transform)

import Array exposing (Array)
import Game exposing (DeltaX(..), DeltaY(..), Located, Positioned, Shake, SpriteIndex(..), X(..), XPos(..), Y(..), YPos(..), moveX, moveY)
import Ports
import Random exposing (Generator, Seed)
import Randomness exposing (probability, shuffle)
import Tile exposing (Kind(..), Tile)


tileCount =
    Game.numTiles * Game.numTiles


type Tiles
    = Tiles (Array Tile)


toArray : Tiles -> Array Tile
toArray tiles =
    case tiles of
        Tiles ts ->
            ts


foldXY : (Positioned {} -> a -> a) -> a -> a
foldXY folder initial =
    List.foldl folder initial allLocations


allLocations : List (Positioned {})
allLocations =
    List.range 0 (Game.numTiles - 1)
        |> List.foldr
            (\y yAcc ->
                List.range 0 (Game.numTiles - 1)
                    |> List.foldr
                        (\x xAcc ->
                            { xPos = XPos x, yPos = YPos y } :: xAcc
                        )
                        yAcc
            )
            []


get : Tiles -> Positioned a -> Tile
get tiles xy =
    case tiles of
        Tiles ts ->
            let
                m : Maybe Tile
                m =
                    toIndex xy
                        |> Maybe.andThen (\i -> Array.get i ts)
            in
            case m of
                Just t ->
                    t

                Nothing ->
                    Tile.wall xy


set : Tile -> Tiles -> Tiles
set tile tiles =
    case tiles of
        Tiles ts ->
            Tiles
                (case toIndex tile of
                    Just i ->
                        Array.set i tile ts

                    Nothing ->
                        ts
                )



-- `replace` is distinct from `set` in that it makes it more convenient to
-- create a fresh tile than a transformation of an existing tile


replace : (Positioned {} -> Tile) -> Tile -> Tiles -> Tiles
replace constructor { xPos, yPos } =
    let
        positioned : Positioned {}
        positioned =
            { xPos = xPos, yPos = yPos }
    in
    constructor positioned |> set


transform : (Tile -> Tile) -> Positioned a -> Tiles -> Tiles
transform transformer positioned tiles =
    set
        (get tiles positioned
            |> transformer
        )
        tiles


filterOutNothings : Array (Maybe a) -> Array a
filterOutNothings =
    Array.foldl
        (\maybe acc ->
            case maybe of
                Just x ->
                    Array.push x acc

                Nothing ->
                    acc
        )
        Array.empty


getNeighbor : Tiles -> Positioned a -> ( DeltaX, DeltaY ) -> Tile
getNeighbor tiles { xPos, yPos } ( dx, dy ) =
    get tiles { xPos = moveX dx xPos, yPos = moveY dy yPos }


inBounds : Positioned a -> Bool
inBounds xy =
    case ( xy.xPos, xy.yPos ) of
        ( XPos x, YPos y ) ->
            x > 0 && y > 0 && x < Game.numTiles - 1 && y < Game.numTiles - 1


toXYPos : Int -> Positioned {}
toXYPos index =
    { xPos =
        XPos
            (modBy Game.numTiles index)
    , yPos =
        YPos
            (index
                // Game.numTiles
            )
    }


toIndex : Positioned a -> Maybe Int
toIndex xy =
    if inBounds xy then
        Just
            (case ( xy.xPos, xy.yPos ) of
                ( XPos x, YPos y ) ->
                    y
                        * Game.numTiles
                        + x
            )

    else
        Nothing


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
                >> Tiles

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


xyGen : Generator (Positioned {})
xyGen =
    let
        coordIntGen =
            Game.numTiles - 1 |> Random.int 0
    in
    Random.map2
        (\xPos yPos -> { xPos = xPos, yPos = yPos })
        (Random.map XPos coordIntGen)
        (Random.map YPos coordIntGen)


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
