module GameModel exposing (GameModel(..), SelectionState(..), State, startLevel)

import Array exposing (Array)
import Dict exposing (Dict)
import Game exposing (Shake, SpriteIndex(..), X(..), Y(..))
import LevelGrid exposing (Positioned, XPos(..), XYPos, YPos(..), plainPositioned)
import Map
import Ports exposing (CommandRecords, MouseX, MouseXY, MouseY, noCmds, withNoCmd)
import Random exposing (Seed)
import Randomness
import Template.Map
import Template.Unit
import Template.Units
import Tile exposing (Tile)
import Tiles exposing (Tiles)
import Unit exposing (Unit)
import Units exposing (Units)


initialSpawnRate =
    15


type GameModel
    = Error String
    | Title (Maybe State) Seed
    | Running State
    | Dead State


type SelectionState
    = SelectUnit
    | SelectMove XYPos


type alias State =
    { seed : Seed
    , tiles : Tiles
    , units : Units
    , shake : Shake
    , mouseXY : MouseXY
    , selection : SelectionState
    }


unitKindfromTemplate : Template.Unit.Kind -> Unit.Kind
unitKindfromTemplate kind =
    case kind of
        Template.Unit.Hat ->
            Unit.Hat


unitfromTemplate : Template.Unit.Unit -> Unit
unitfromTemplate unitTemplate =
    { kind = unitKindfromTemplate unitTemplate.kind
    }


unitsfromTemplate : Template.Map.Map -> Units
unitsfromTemplate mapTemplate =
    Template.Units.fold
        (\xy unitTemplate -> Units.set xy (unitfromTemplate unitTemplate))
        Units.empty
        mapTemplate.units


startLevel : Seed -> Template.Map.Map -> GameModel
startLevel seedIn mapTemplate =
    let
        ( levelRes, seed1 ) =
            Random.step Map.generateLevel seedIn

        units : Units
        units =
            unitsfromTemplate mapTemplate

        stateRes : Result String State
        stateRes =
            Result.map
                (\tiles ->
                    { seed = seedIn
                    , tiles = tiles
                    , units = units
                    , shake =
                        { amount = 0
                        , x = X 0
                        , y = Y 0
                        }
                    , mouseXY = { x = 0, y = 0 }
                    , selection = SelectUnit
                    }
                )
                levelRes
    in
    case stateRes of
        Err e ->
            Error e

        Ok s ->
            Running s



-- I think this might reverse the order of the list, but for my current purposes,
-- I don't care whether it does or not.


toResultOfList : List (Result e a) -> Result e (List a)
toResultOfList results =
    toResultOfListHelper results []


toResultOfListHelper results output =
    case results of
        [] ->
            Ok output

        (Ok a) :: rest ->
            a
                :: output
                |> toResultOfListHelper rest

        (Err e) :: _ ->
            Err e


runningWithNoCmds state =
    ( Running state
    , noCmds
    )


runningWithCmds ( state, cmds ) =
    ( Running state
    , cmds
    )
