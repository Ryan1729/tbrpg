module Units exposing (GetError, RemoveError, Units, empty, fold, get, remove, set)

import LevelGrid exposing (XYPos)
import PerTile.Sparse exposing (Sparse)
import Template.Map exposing (Map)
import Unit exposing (Unit)


type alias Units =
    Sparse Unit


empty : Units
empty =
    PerTile.Sparse.empty


type alias GetError =
    PerTile.Sparse.GetError


get : Units -> XYPos -> Result PerTile.Sparse.GetError Unit
get =
    PerTile.Sparse.get


set : XYPos -> Unit -> Units -> Units
set =
    PerTile.Sparse.set


fold : (XYPos -> Unit -> a -> a) -> a -> Units -> a
fold =
    PerTile.Sparse.fold


type alias RemoveError =
    PerTile.Sparse.RemoveError


remove : XYPos -> Units -> Result PerTile.Sparse.RemoveError Units
remove =
    PerTile.Sparse.remove
