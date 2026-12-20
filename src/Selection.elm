module Selection exposing (..)

import LevelGrid exposing (XYPos)


type Selection
    = SelectUnit
    | SelectUnitMenu { unitAt : XYPos }
    | SelectMove { unitAt : XYPos }


default : Selection
default =
    SelectUnit
