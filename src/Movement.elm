module Movement exposing (..)

import LevelGrid exposing (Positioned, XPos(..), XYPos, YPos(..), getLocated)
import Tiles exposing (Tiles)
import Units exposing (Units)


type Error
    = Get Units.GetError
    | Remove Units.RemoveError


type alias Outcome =
    { tiles : Tiles, units : Units }


try : Tiles -> Units -> { from : XYPos, to : XYPos } -> Result Error Outcome
try tiles units { from, to } =
    Units.get units from
        |> Result.mapError Get
        |> Result.andThen
            (\toMove ->
                -- TODO check tiles, and possible modify them at this time
                Units.remove from units
                    |> Result.mapError Remove
                    |> Result.map (\newUnits -> Units.set to toMove newUnits)
                    |> Result.map (\newUnits -> { tiles = tiles, units = newUnits })
            )
