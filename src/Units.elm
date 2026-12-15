module Units exposing (Units, empty, fold, set)

import LevelGrid exposing (XYPos)
import PerTile.Sparse exposing (Sparse)
import Template.Map exposing (Map)
import Unit exposing (Unit)


type alias Units =
    Sparse Unit


empty : Units
empty =
    PerTile.Sparse.empty


set : XYPos -> Unit -> Units -> Units
set =
    PerTile.Sparse.set


fold : (XYPos -> Unit -> a -> a) -> a -> Units -> a
fold =
    PerTile.Sparse.fold
