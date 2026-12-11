module GameModel exposing (GameModel(..), MouseX, MouseY, State, startLevel)

import Array exposing (Array)
import Dict exposing (Dict)
import Game exposing (DeltaX(..), DeltaY(..), LevelNum, Positioned, Score(..), Shake, SpriteIndex(..), X(..), XPos(..), Y(..), YPos(..), plainPositioned)
import Map
import Ports exposing (CommandRecords, noCmds, withNoCmd)
import Random exposing (Seed)
import Randomness
import Tile exposing (Tile)
import Tiles exposing (Tiles)


initialSpawnRate =
    15


type GameModel
    = Error String
    | Title (Maybe State) Seed
    | Running State
    | Dead State


type alias MouseX =
    Int


type alias MouseY =
    Int


type alias State =
    { player : Positioned {}
    , seed : Seed
    , tiles : Tiles
    , shake : Shake
    , mouseX : MouseX
    , mouseY : MouseY
    }


startLevel : Seed -> GameModel
startLevel seedIn =
    let
        ( levelRes, seed1 ) =
            Random.step Map.generateLevel seedIn

        stateRes : Result String State
        stateRes =
            Result.map
                (\tiles ->
                    { player = { xPos = XPos 0, yPos = YPos 0 }
                    , seed = seedIn
                    , tiles = tiles
                    , shake =
                        { amount = 0
                        , x = X 0
                        , y = Y 0
                        }
                    , mouseX = 0
                    , mouseY = 0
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
