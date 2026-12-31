module Unit exposing (..)

import Array
import Game exposing (Shake, SpriteIndex(..))
import Pixel.Pixel exposing (Located)
import Ports



-- This is a placeholder set of kinds. We expect we will have _some_ kind of tag eventually though.


type Kind
    = Hat


type alias Unit =
    { kind : Kind

    -- currentHP : HP
    -- maxHP : HP
    }



-- TODO Probably add more arguments later


hat : Unit
hat =
    withKind Hat


withKind : Kind -> Unit
withKind kind =
    { kind = kind }
