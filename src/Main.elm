module Main exposing (..)

import Array exposing (Array)
import Browser
import Browser.Events
import Game exposing (DeltaX(..), DeltaY(..), H(..), LevelNum(..), Located, Positioned, Score(..), ScoreRow, Shake, SpriteIndex(..), W(..), X(..), Y(..), levelNumToString, moveX, moveY, screenShake)
import GameModel exposing (GameModel(..), MouseX, MouseY, State, startLevel)
import Html
import Json.Decode as JD
import Map
import Ports exposing (Colour(..), Sound(..), TextSpec, noCmds, withNoCmd)
import Random exposing (Seed)
import Tile
import Tiles exposing (Tiles)


main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }


type alias Model =
    { game : GameModel
    }


startGame : Seed -> GameModel
startGame seedIn =
    -- TODO have a main menu etc. then start levels as a separate step
    startLevel seedIn


draw : Model -> ( Model, CommandRecords )
draw model =
    let
        { game } =
            model

        gameToModel g =
            { model | game = g }
    in
    case game of
        Title Nothing _ ->
            ( model
            , drawTitle Array.empty
            )

        Title (Just state) seed ->
            let
                ( newState, cmds ) =
                    drawState state
            in
            ( newState, drawTitle cmds )
                |> withCmdsMap (\s -> Title (Just s) seed |> gameToModel)

        Running state ->
            drawState state
                |> withCmdsMap (Running >> gameToModel)

        Dead state ->
            drawState state
                |> withCmdsMap (Dead >> gameToModel)

        Error _ ->
            ( model
            , Array.push Ports.drawOverlay Array.empty
            )


type alias CommandRecords =
    Array Ports.CommandRecord


drawTitle : CommandRecords -> CommandRecords
drawTitle =
    let
        halfHeight =
            case Game.pixelHeight of
                H h ->
                    h / 2
    in
    Array.push Ports.drawOverlay
        >> pushText
            { text = "TBRPG"
            , size = 70
            , centered = True
            , y = halfHeight - 110 |> Y
            , colour = White
            }


pushText : TextSpec -> CommandRecords -> CommandRecords
pushText textSpec =
    Ports.drawText textSpec
        |> Array.push


drawState : State -> ( State, CommandRecords )
drawState stateIn =
    let
        ( shake, seed ) =
            Random.step (screenShake stateIn.shake) stateIn.seed

        state =
            { stateIn | shake = shake, seed = seed }

        ( newTiles, cmds1 ) =
            drawTiles state.shake ( state.tiles, noCmds )

        cmds =
            pushText
                { text = String.fromInt state.mouseX ++ ", " ++ String.fromInt state.mouseY
                , size = 32
                , centered = False
                , y = Y 32
                , colour = White
                }
                cmds1
    in
    ( { state | tiles = newTiles }
    , cmds
    )


drawTiles : Shake -> ( Tiles, CommandRecords ) -> ( Tiles, CommandRecords )
drawTiles shake =
    Tiles.foldXY
        (\xy ( tiles, oldCmds ) ->
            let
                tile =
                    Tiles.get tiles xy

                ( newTile, newCmds ) =
                    Tile.draw shake ( tile, oldCmds )
            in
            ( Tiles.transform (\_ -> newTile) newTile tiles, newCmds )
        )


arrayAndThen : (a -> Array b) -> Array a -> Array b
arrayAndThen callback array =
    Array.foldl
        (\a acc ->
            Array.append acc (callback a)
        )
        Array.empty
        array


type alias Flags =
    { seed : Int
    }


decodeFlags : JD.Decoder Flags
decodeFlags =
    JD.map Flags
        (JD.field "seed" JD.int)


init : JD.Value -> ( Model, Cmd Msg )
init flags =
    ( case JD.decodeValue decodeFlags flags of
        Ok { seed } ->
            { game =
                Random.initialSeed seed
                    |> Title Nothing
            }

        Err error ->
            { game =
                "Error decoding flags: "
                    ++ JD.errorToString error
                    |> Error
            }
    , Ports.setCanvasDimensions ( Game.pixelWidth, Game.pixelHeight )
        |> Array.repeat 1
        |> Ports.perform
    )


tick : State -> ( GameModel, CommandRecords )
tick stateIn =
    ( Running stateIn, noCmds )


performWithModel : ( Model, CommandRecords ) -> ( Model, Cmd msg )
performWithModel ( model, cmds ) =
    ( model, Ports.perform cmds )


update msg model =
    case msg of
        Tick ->
            draw model
                |> performWithModel

        Input input ->
            let
                ( game, updateCmds ) =
                    updateGame input model.game

                newModel =
                    { model | game = game }

                ( finalModel, drawCmds ) =
                    draw newModel
            in
            ( finalModel
            , drawCmds
                |> Array.append updateCmds
                |> Ports.perform
            )


withCmdsMap : (a -> b) -> ( a, CommandRecords ) -> ( b, CommandRecords )
withCmdsMap mapper ( a, cmds ) =
    ( mapper a, cmds )


updateGame : Input -> GameModel -> ( GameModel, Ports.CommandRecords )
updateGame input model =
    case model of
        Title _ seed ->
            startGame seed
                |> withNoCmd

        Running state ->
            case input of
                -- placeholders for later
                Up ->
                    Running state |> withNoCmd

                Down ->
                    Running state |> withNoCmd

                Left ->
                    Running state |> withNoCmd

                Right ->
                    Running state |> withNoCmd

                MouseMove x y ->
                    Running { state | mouseX = x, mouseY = y } |> withNoCmd

                MouseUp _ ->
                    Running state |> withNoCmd

                Other ->
                    Running state |> withNoCmd

        Dead state ->
            Title (Just state) state.seed
                |> withNoCmd

        Error _ ->
            withNoCmd model


subscriptions _ =
    Sub.batch
        [ Browser.Events.onAnimationFrame (\_ -> Tick)
        , JD.field "key" JD.string
            |> JD.map keyToInputMsg
            |> Browser.Events.onKeyDown
        , JD.map2 (\x y -> Input (MouseMove x y)) (JD.field "layerX" JD.int) (JD.field "layerY" JD.int)
            |> Browser.Events.onMouseMove
        , JD.map (Input << MouseUp) decodeButtons
            |> Browser.Events.onMouseUp
        ]


type Msg
    = Tick
    | Input Input



-- See https://developer.mozilla.org/en-US/docs/Web/API/MouseEvent/buttons


type alias MouseFlags =
    Int


decodeButtons : JD.Decoder MouseFlags
decodeButtons =
    JD.field "buttons" JD.int


type Input
    = Other
    | Up
    | Down
    | Left
    | Right
    | MouseMove MouseX MouseY
    | MouseUp MouseFlags


keyToInputMsg : String -> Msg
keyToInputMsg s =
    Input
        (case s of
            "ArrowUp" ->
                Up

            "w" ->
                Up

            "ArrowDown" ->
                Down

            "s" ->
                Down

            "ArrowLeft" ->
                Left

            "a" ->
                Left

            "ArrowRight" ->
                Right

            "d" ->
                Right

            _ ->
                Other
        )


view model =
    case model.game of
        Error e ->
            Html.text e

        _ ->
            Html.text ""
