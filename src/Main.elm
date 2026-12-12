module Main exposing (..)

import Array exposing (Array)
import Browser
import Browser.Events
import Game exposing (H(..), Located, Shake, SpriteIndex(..), W(..), X(..), Y(..), screenShake)
import GameModel exposing (GameModel(..), State, startLevel)
import Html
import Json.Decode as JD
import LevelGrid exposing (DeltaX(..), DeltaY(..), Positioned, XPos(..), XYPos, YPos(..), dist, moveX, moveY, pixelHeight, pixelWidth, tileSize)
import Map
import Overlay exposing (Overlay)
import Ports exposing (Colour(..), MouseFlags, MouseX, MouseXY, MouseY, Sound(..), TextSpec, noCmds, withNoCmd)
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
            case pixelHeight of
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

        cmds2 =
            drawTileOverlays state.shake state.mouseXY newTiles cmds1

        cmds =
            pushText
                { text = String.fromFloat state.mouseXY.x ++ ", " ++ String.fromFloat state.mouseXY.y
                , size = 32
                , centered = False
                , y = Y 32
                , colour = White
                }
                cmds2
    in
    ( { state | tiles = newTiles }
    , cmds
    )


drawTiles : Shake -> ( Tiles, CommandRecords ) -> ( Tiles, CommandRecords )
drawTiles shake =
    LevelGrid.foldXY
        (\xy ( tiles, oldCmds ) ->
            let
                tile =
                    Tiles.get tiles xy

                ( newTile, newCmds ) =
                    Tile.draw shake ( tile, oldCmds )
            in
            ( Tiles.set newTile tiles, newCmds )
        )


moveSpriteIndex : SpriteIndex
moveSpriteIndex =
    SpriteIndex 8



{- TODO add more params indicating things like movement radius, etc -}


movementOverlay : Tiles -> XYPos -> Overlay
movementOverlay tiles centerXY =
    LevelGrid.foldXY
        (\xy acc ->
            if dist centerXY xy < 5 && Tiles.isPassable tiles xy then
                Overlay.set xy moveSpriteIndex acc

            else
                acc
        )
        Overlay.empty


mouseXYToPosition : MouseXY -> Positioned {}
mouseXYToPosition { x, y } =
    { xPos = LevelGrid.fractionToPosition x |> XPos
    , yPos = LevelGrid.fractionToPosition y |> YPos
    }


drawTileOverlays : Shake -> MouseXY -> Tiles -> CommandRecords -> CommandRecords
drawTileOverlays shake mouseXY tiles oldCmds =
    let
        centerXY : Positioned {}
        centerXY =
            mouseXYToPosition mouseXY

        overlay : Overlay
        overlay =
            movementOverlay tiles centerXY
    in
    Overlay.fold (\xy sprite -> Array.push (Ports.drawSprite shake (LevelGrid.getLocated xy) sprite)) oldCmds overlay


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
    , Ports.setCanvasDimensions ( pixelWidth, pixelHeight )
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
                    Running { state | mouseXY = { x = x, y = y } } |> withNoCmd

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
        , Ports.onMouseMove
            (\res ->
                case res of
                    Ok xy ->
                        Input (MouseMove xy.x xy.y)

                    Err _ ->
                        Input Other
            )
        , Ports.mouseUp (Input << MouseUp)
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
