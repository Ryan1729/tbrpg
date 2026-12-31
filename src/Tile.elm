module Tile exposing (..)

import Array exposing (Array)
import Game exposing (Shake, SpriteIndex(..))
import LevelGrid exposing (Positioned, XPos(..), YPos(..), getLocated)
import Pixel.Pixel exposing (Located)
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))
import Ports


type Kind
    = Floor
    | Wall
    | Exit


type alias Tile =
    Positioned
        { kind : Kind
        }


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
