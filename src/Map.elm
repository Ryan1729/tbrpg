module Map exposing (Level, generateLevel)

import Array exposing (Array)
import Game exposing (DeltaX(..), DeltaY(..), LevelNum(..), Located, Positioned, X(..), Y(..), moveX, moveY)
import Random exposing (Generator, Seed)
import Randomness
import Tile exposing (Kind(..), Tile)
import Tiles exposing (Tiles)


type alias Level =
    Tiles


generateLevel : Generator (Result String Level)
generateLevel =
    Random.andThen
        (\tilesResult ->
            case tilesResult of
                Err e ->
                    Err e
                        |> Random.constant

                Ok tiles ->
                    Random.constant (Ok tiles)
                        |> Random.map (Result.mapError Tiles.noPassableTileToString)
        )
        tilesGen
        |> Randomness.tryTo


tilesGen : Generator (Result String Tiles)
tilesGen =
    Random.map
        (\( tiles, passableCount ) ->
            Ok tiles
        )
        Tiles.possiblyDisconnectedTilesGen


getConnectedTiles : Tiles -> Tile -> Generator (List Tile)
getConnectedTiles tiles tile =
    getConnectedTilesHelper tiles [ tile ] [ tile ]


getConnectedTilesHelper : Tiles -> List Tile -> List Tile -> Generator (List Tile)
getConnectedTilesHelper tiles connectedTiles frontier =
    case pop frontier of
        Nothing ->
            Random.constant connectedTiles

        Just ( newFrontier, popped ) ->
            Tiles.getAdjacentPassableNeighbors tiles popped
                |> Random.andThen
                    (\passableNeighbors ->
                        let
                            uncheckedNeighbors =
                                List.filter (\t -> List.member t connectedTiles |> not) passableNeighbors
                        in
                        getConnectedTilesHelper
                            tiles
                            (connectedTiles ++ uncheckedNeighbors)
                            (newFrontier ++ uncheckedNeighbors)
                    )


pop : List a -> Maybe ( List a, a )
pop list =
    let
        newLength =
            List.length list - 1
    in
    List.drop newLength list
        |> List.head
        |> Maybe.map
            (\popped ->
                ( List.take newLength list, popped )
            )
