module Tile exposing (..)

import Array exposing (Array)
import Game exposing (Located, Positioned, Shake, SpriteIndex(..), X(..), XPos(..), Y(..), YPos(..))
import Ports


type Kind
    = Floor
    | Wall
    | Exit


type alias Tile =
    Positioned
        { kind : Kind
        }


getLocated : Tile -> Located {}
getLocated { xPos, yPos } =
    case ( xPos, yPos ) of
        ( XPos xP, YPos yP ) ->
            { x = toFloat xP |> X, y = toFloat yP |> Y }


draw : Shake -> ( Tile, Ports.CommandRecords ) -> ( Tile, Ports.CommandRecords )
draw shake ( tile, commandsIn ) =
    let
        located =
            getLocated tile

        commands =
            Array.push
                (sprite tile.kind
                    |> Ports.drawSprite shake located
                )
                commandsIn
    in
    ( tile, commands )


sprite : Kind -> SpriteIndex
sprite kind =
    case kind of
        Floor ->
            SpriteIndex 2

        Wall ->
            SpriteIndex 3

        Exit ->
            SpriteIndex 11


floor : Positioned a -> Tile
floor =
    withKind Floor


wall : Positioned a -> Tile
wall =
    withKind Wall


exit : Positioned a -> Tile
exit =
    withKind Exit


withKind : Kind -> (Positioned a -> Tile)
withKind kind { xPos, yPos } =
    { kind = kind, xPos = xPos, yPos = yPos }


isPassable tile =
    case tile.kind of
        Floor ->
            True

        Wall ->
            False

        Exit ->
            True
