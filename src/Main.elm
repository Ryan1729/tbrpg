module Main exposing (..)

import Array exposing (Array)
import Browser
import Browser.Events
import CommandRecord exposing (Colour(..), CommandRecords, MouseX, MouseXY, MouseY, Sound(..), TextSpec, noCmds, withNoCmd)
import Draw exposing (mouseXYToPosition)
import Game exposing (Shake, SpriteIndex(..), screenShake)
import GameModel exposing (GameModel(..), State, startLevel)
import Html
import Json.Decode as JD
import LevelGrid exposing (DeltaX(..), DeltaY(..), Positioned, XPos(..), XYPos, YPos(..), dist, getLocated, moveX, moveXY, moveY, pixelHeight, pixelWidth)
import Map
import MouseButton exposing (MouseButton)
import Movement
import Overlay exposing (Overlay)
import Pixel.H as H exposing (H(..))
import Pixel.Pixel exposing (Located, Sized)
import Pixel.W as W exposing (W(..))
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))
import Ports
import Random exposing (Seed)
import Selection exposing (Selection(..))
import Template.Map
import Template.Maps
import Template.Menus exposing (MenuAction, MenuEntry)
import Template.Units
import Tile
import Tiles exposing (Tiles)
import Unit exposing (Unit)
import Units exposing (Units)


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
    -- TODO have a main menu etc. then start levels as a separate step.
    -- TODO somehow select which level to play from the available templates
    let
        mapTemplate : Template.Map.Map
        mapTemplate =
            Template.Maps.first
    in
    startLevel seedIn mapTemplate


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
    , CommandRecord.setCanvasDimensions ( pixelWidth, pixelHeight )
        |> Array.repeat 1
        |> Ports.perform
    )


tick : State -> ( GameModel, CommandRecords )
tick stateIn =
    ( Running stateIn, noCmds )


performWithModel : ( Model, CommandRecords ) -> ( Model, Cmd msg )
performWithModel ( model, cmds ) =
    ( model, Ports.perform cmds )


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
            , Draw.title Array.empty
            )

        Title (Just state) seed ->
            let
                ( newState, cmds ) =
                    Draw.state state
            in
            ( newState, Draw.title cmds )
                |> withCmdsMap (\s -> Title (Just s) seed |> gameToModel)

        Running state ->
            Draw.state state
                |> withCmdsMap (Running >> gameToModel)

        Dead state ->
            Draw.state state
                |> withCmdsMap (Dead >> gameToModel)

        Error _ ->
            ( model
            , Array.push CommandRecord.drawOverlay Array.empty
            )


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


type MenuSelection
    = Cancel
    | MenuEntry MenuEntry


mouseXYToUnitMenuSelection : MouseXY -> MenuSelection
mouseXYToUnitMenuSelection mouseXY =
    -- TODO do hit-testing with menu rectangles
    Cancel


applyMenuAction : MenuAction -> State -> State
applyMenuAction action state =
    -- TODO handle action
    state


updateGame : Input -> GameModel -> ( GameModel, CommandRecord.CommandRecords )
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
                    Running { state | mouseXY = { x = x, y = y } } |> withNoCmd

                MouseUp button ->
                    if button == MouseButton.Main then
                        case state.selection of
                            SelectUnit ->
                                let
                                    mouseAt =
                                        mouseXYToPosition state.mouseXY
                                in
                                case mouseAt |> Units.get state.units of
                                    Ok _ ->
                                        Running { state | selection = SelectUnitMenu { unitAt = mouseAt } } |> withNoCmd

                                    Err _ ->
                                        Running state |> withNoCmd

                            SelectUnitMenu unitAt ->
                                case mouseXYToUnitMenuSelection state.mouseXY of
                                    Cancel ->
                                        Running { state | selection = SelectUnit } |> withNoCmd

                                    MenuEntry entry ->
                                        applyMenuAction entry.action state
                                            |> Running
                                            |> withNoCmd

                            SelectMove { unitAt } ->
                                case Movement.try state.tiles state.units { from = unitAt, to = mouseXYToPosition state.mouseXY } of
                                    Err _ ->
                                        Running state |> withNoCmd

                                    Ok { tiles, units } ->
                                        Running { state | tiles = tiles, units = units, selection = Selection.default } |> withNoCmd

                    else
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
        , Ports.onMouseMove
            (\res ->
                case res of
                    Ok xy ->
                        Input (MouseMove xy.x xy.y)

                    Err _ ->
                        Input Other
            )
        , Ports.onMouseUp (Input << MouseUp)
        ]


type Msg
    = Tick
    | Input Input


type Input
    = Other
    | Up
    | Down
    | Left
    | Right
    | MouseMove MouseX MouseY
    | MouseUp MouseButton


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
