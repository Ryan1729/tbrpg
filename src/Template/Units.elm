module Template.Units exposing (Units, empty, fold, fromList, set)

import LevelGrid exposing (XYPos)
import PerTile.Sparse exposing (Sparse)
import Template.Unit exposing (Unit)


type alias Units =
    Sparse Unit


empty : Units
empty =
    PerTile.Sparse.empty


fromList : List ( XYPos, Unit ) -> Units
fromList =
    PerTile.Sparse.fromList


set : XYPos -> Unit -> Units -> Units
set =
    PerTile.Sparse.set


fold : (XYPos -> Unit -> a -> a) -> a -> Units -> a
fold =
    PerTile.Sparse.fold
