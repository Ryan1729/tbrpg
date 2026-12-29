module Draw exposing (drawState, drawTitle, mouseXYToPosition)

import Array exposing (Array)
import Browser
import Browser.Events
import CommandRecord exposing (Colour(..), CommandRecords, MouseX, MouseXY, MouseY, Sound(..), TextSpec, noCmds, withNoCmd)
import Game exposing (H(..), Located, Shake, SpriteIndex(..), W(..), X(..), Y(..), screenShake)
import GameModel exposing (GameModel(..), State, startLevel)
import Html
import Json.Decode as JD
import LevelGrid exposing (DeltaX(..), DeltaY(..), Positioned, XPos(..), XYPos, YPos(..), dist, getLocated, moveX, moveXY, moveY, pixelHeight, pixelWidth, tileSize)
import Map
import MouseButton
import Overlay exposing (Overlay)
import Random exposing (Seed)
import Selection exposing (Selection(..))
import Template.Map
import Template.Maps
import Template.Units
import Tile exposing (Tile)
import Tiles exposing (Tiles)
import Unit exposing (Unit)
import Units exposing (Units)


drawTitle : CommandRecords -> CommandRecords
drawTitle =
    let
        halfHeight =
            case pixelHeight of
                H h ->
                    h / 2
    in
    Array.push CommandRecord.drawOverlay
        >> pushText
            { text = "TBRPG"
            , size = 70
            , centered = True
            , y = halfHeight - 110 |> Y
            , colour = White
            }


pushText : TextSpec -> CommandRecords -> CommandRecords
pushText textSpec =
    CommandRecord.drawText textSpec
        |> Array.push


debugDrawInfo : State -> CommandRecords -> CommandRecords
debugDrawInfo state =
    pushText
        { text = String.fromFloat state.mouseXY.x ++ ", " ++ String.fromFloat state.mouseXY.y
        , size = 32
        , centered = False
        , y = Y 32
        , colour = White
        }
        >> pushText
            { text =
                case state.selection of
                    SelectUnit ->
                        "SelectUnit"

                    SelectUnitMenu _ ->
                        "SelectUnitMenu"

                    SelectMove _ ->
                        "SelectMove"
            , size = 32
            , centered = False
            , y = Y 64
            , colour = White
            }


drawSelectrum : State -> CommandRecords -> CommandRecords
drawSelectrum { shake, mouseXY, selection } =
    Array.push
        (SpriteIndex 74
            |> CommandRecord.drawSprite shake (mouseXYToPosition mouseXY |> getLocated)
        )


drawState : State -> ( State, CommandRecords )
drawState stateIn =
    let
        ( shake, seed ) =
            Random.step (screenShake stateIn.shake) stateIn.seed

        state =
            { stateIn | shake = shake, seed = seed }

        cmds =
            drawTiles state noCmds
                |> drawTileOverlays state
                |> drawUnits state
                |> drawSelectrum state
                |> drawMenu state
                |> debugDrawInfo state
    in
    ( state
    , cmds
    )


tileSprite : Tile.Kind -> SpriteIndex
tileSprite kind =
    case kind of
        Tile.Floor ->
            SpriteIndex 32

        Tile.Wall ->
            SpriteIndex 33

        Tile.Exit ->
            SpriteIndex 43


drawTile : Shake -> Tile -> CommandRecord.CommandRecords -> CommandRecord.CommandRecords
drawTile shake tile commandsIn =
    let
        located =
            getLocated tile
    in
    Array.push
        (tileSprite tile.kind
            |> CommandRecord.drawSprite shake located
        )
        commandsIn


drawTiles : State -> CommandRecords -> CommandRecords
drawTiles { shake, tiles } =
    LevelGrid.foldXY
        (\xy oldCmds ->
            let
                tile =
                    Tiles.get tiles xy
            in
            drawTile shake tile oldCmds
        )


drawUnit : Shake -> Located ignored -> Unit -> CommandRecord.CommandRecords -> CommandRecord.CommandRecords
drawUnit shake located unit commandsIn =
    Array.push
        (unitSprite unit.kind
            |> CommandRecord.drawSprite shake located
        )
        commandsIn


unitSprite : Unit.Kind -> SpriteIndex
unitSprite kind =
    case kind of
        Unit.Hat ->
            SpriteIndex 0


drawUnits : State -> CommandRecords -> CommandRecords
drawUnits { shake, units } oldCmds =
    let
        folder : XYPos -> Unit -> CommandRecords -> CommandRecords
        folder xy unit cmds =
            drawUnit shake (getLocated xy) unit cmds
    in
    Units.fold
        folder
        oldCmds
        units


moveSpriteIndex : SpriteIndex
moveSpriteIndex =
    SpriteIndex 65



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


drawTileOverlaysCenteredAt : XYPos -> State -> CommandRecords -> CommandRecords
drawTileOverlaysCenteredAt centerXY { shake, tiles } oldCmds =
    let
        overlay : Overlay
        overlay =
            movementOverlay tiles centerXY
    in
    Overlay.fold (\xy sprite -> Array.push (CommandRecord.drawSprite shake (LevelGrid.getLocated xy) sprite)) oldCmds overlay


drawTileOverlays : State -> CommandRecords -> CommandRecords
drawTileOverlays ({ shake, tiles, selection } as state) oldCmds =
    case selection of
        SelectUnit ->
            oldCmds

        SelectUnitMenu { unitAt } ->
            drawTileOverlaysCenteredAt unitAt state oldCmds

        SelectMove { unitAt } ->
            drawTileOverlaysCenteredAt unitAt state oldCmds


drawUnitMenu : XYPos -> State -> CommandRecords -> CommandRecords
drawUnitMenu unitAt ({ shake } as state) oldCmds =
    -- FIXME draw nine slice with text labels based upon how many menu entries there are
    -- once we have confirmed this gets drawn
    Array.push
        (SpriteIndex 1
            |> CommandRecord.drawSprite shake (unitAt |> getLocated)
        )
        oldCmds


drawMenu : State -> CommandRecords -> CommandRecords
drawMenu ({ shake, selection } as state) oldCmds =
    case selection of
        SelectUnit ->
            oldCmds

        SelectUnitMenu { unitAt } ->
            drawUnitMenu unitAt state oldCmds

        SelectMove { unitAt } ->
            drawTileOverlaysCenteredAt unitAt state oldCmds
