module Unit exposing (..)

import Array
import Game exposing (Located, Shake, SpriteIndex(..))
import Ports



-- This is a placeholder set of kinds. We expect we will have _some_ kind of tag eventually though.


type Kind
    = Hat


type alias Unit =
    { kind : Kind

    -- currentHP : HP
    -- maxHP : HP
    }


draw : Shake -> Located ignored -> Unit -> Ports.CommandRecords -> Ports.CommandRecords
draw shake located unit commandsIn =
    Array.push
        (sprite unit.kind
            |> Ports.drawSprite shake located
        )
        commandsIn


sprite : Kind -> SpriteIndex
sprite kind =
    case kind of
        Hat ->
            SpriteIndex 0



-- TODO Probably add more arguments later


hat : Unit
hat =
    withKind Hat


withKind : Kind -> Unit
withKind kind =
    { kind = kind }
