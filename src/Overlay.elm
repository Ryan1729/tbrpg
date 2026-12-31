module Overlay exposing (Overlay, empty, fold, set)

import Array exposing (Array)
import Game exposing (Shake, SpriteIndex(..))
import LevelGrid exposing (DeltaX(..), DeltaY(..), Positioned, XPos(..), YPos(..), moveX, moveY)
import PerTile.Sparse exposing (Sparse)
import Pixel.Pixel exposing (Located)
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))
import Ports
import Random exposing (Generator, Seed)
import Randomness exposing (probability, shuffle)
import Tile exposing (Kind(..), Tile)
import Tiles exposing (Tiles)


type alias Overlay =
    Sparse SpriteIndex


empty : Overlay
empty =
    PerTile.Sparse.empty


set : Positioned {} -> SpriteIndex -> Overlay -> Overlay
set =
    PerTile.Sparse.set


fold : (Positioned {} -> SpriteIndex -> b -> b) -> b -> Overlay -> b
fold =
    PerTile.Sparse.fold
