module Selection exposing (..)

import LevelGrid exposing (XYPos)


type Selection
    = SelectUnit
    | SelectMove XYPos


default : Selection
default =
    SelectUnit
