module Draw exposing (mouseXYToPosition, state, title)

import Array exposing (Array)
import Browser
import Browser.Events
import CommandRecord exposing (Colour(..), CommandRecords, MouseX, MouseXY, MouseY, Sound(..), TextSpec, noCmds, withNoCmd)
import Game exposing (Shake, SpriteIndex(..), screenShake)
import GameModel exposing (GameModel(..), State, startLevel)
import Html
import Json.Decode as JD
import LevelGrid exposing (DeltaX(..), DeltaY(..), Positioned, XPos(..), XYPos, YPos(..), dist, getLocated, moveX, moveXY, moveY, pixelHeight, pixelWidth)
import Map
import MouseButton
import Overlay exposing (Overlay)
import Pixel.H as H exposing (H(..))
import Pixel.Pixel exposing (Located, Sized)
import Pixel.W as W exposing (W(..))
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))
import Random exposing (Seed)
import Selection exposing (Selection(..))
import Template.Map
import Template.Maps
import Template.Units
import Tile exposing (Tile)
import Tiles exposing (Tiles)
import Unit exposing (Unit)
import Units exposing (Units)


title : CommandRecords -> CommandRecords
title =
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
debugDrawInfo { mouseXY, selection } =
    pushText
        { text = String.fromFloat mouseXY.x ++ ", " ++ String.fromFloat mouseXY.y
        , size = 32
        , centered = False
        , y = Y 32
        , colour = White
        }
        >> pushText
            { text =
                case selection of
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


selectrum : State -> CommandRecords -> CommandRecords
selectrum { shake, mouseXY, selection } =
    Array.push
        (SpriteIndex 74
            |> CommandRecord.drawSprite shake (mouseXYToPosition mouseXY |> getLocated)
        )


state : State -> ( State, CommandRecords )
state stateIn =
    let
        ( shake, seed ) =
            Random.step (screenShake stateIn.shake) stateIn.seed

        state_ =
            { stateIn | shake = shake, seed = seed }

        cmds =
            tiles state_ noCmds
                |> tileOverlays state_
                |> units state_
                |> selectrum state_
                |> menu state_
                |> debugDrawInfo state_
    in
    ( state_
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


tile : Shake -> Tile -> CommandRecord.CommandRecords -> CommandRecord.CommandRecords
tile shake tile_ commandsIn =
    let
        located =
            getLocated tile_
    in
    Array.push
        (tileSprite tile_.kind
            |> CommandRecord.drawSprite shake located
        )
        commandsIn


tiles : State -> CommandRecords -> CommandRecords
tiles state_ =
    LevelGrid.foldXY
        (\xy oldCmds ->
            tile state_.shake (Tiles.get state_.tiles xy) oldCmds
        )


unit : Shake -> Located ignored -> Unit -> CommandRecord.CommandRecords -> CommandRecord.CommandRecords
unit shake located { kind } commandsIn =
    Array.push
        (unitSprite kind
            |> CommandRecord.drawSprite shake located
        )
        commandsIn


unitSprite : Unit.Kind -> SpriteIndex
unitSprite kind =
    case kind of
        Unit.Hat ->
            SpriteIndex 0


units : State -> CommandRecords -> CommandRecords
units state_ oldCmds =
    let
        folder : XYPos -> Unit -> CommandRecords -> CommandRecords
        folder xy unit_ cmds =
            unit state_.shake (getLocated xy) unit_ cmds
    in
    Units.fold
        folder
        oldCmds
        state_.units


moveSpriteIndex : SpriteIndex
moveSpriteIndex =
    SpriteIndex 65



{- TODO add more params indicating things like movement radius, etc -}


movementOverlay : Tiles -> XYPos -> Overlay
movementOverlay tiles_ centerXY =
    LevelGrid.foldXY
        (\xy acc ->
            if dist centerXY xy < 5 && Tiles.isPassable tiles_ xy then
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


tileOverlaysCenteredAt : XYPos -> State -> CommandRecords -> CommandRecords
tileOverlaysCenteredAt centerXY state_ oldCmds =
    let
        overlay : Overlay
        overlay =
            movementOverlay state_.tiles centerXY
    in
    Overlay.fold (\xy sprite -> Array.push (CommandRecord.drawSprite state_.shake (LevelGrid.getLocated xy) sprite)) oldCmds overlay


tileOverlays : State -> CommandRecords -> CommandRecords
tileOverlays ({ selection } as state_) oldCmds =
    case selection of
        SelectUnit ->
            oldCmds

        SelectUnitMenu { unitAt } ->
            tileOverlaysCenteredAt unitAt state_ oldCmds

        SelectMove { unitAt } ->
            tileOverlaysCenteredAt unitAt state_ oldCmds


unitMenu : XYPos -> State -> CommandRecords -> CommandRecords
unitMenu unitAt ({ shake } as state_) oldCmds =
    let
        destinationRect : Sized {}
        destinationRect =
            { x =
                if LevelGrid.onLeftSide unitAt.xPos then
                    LevelGrid.halfPixelX

                else
                    LevelGrid.zeroPixelX
            , y = LevelGrid.zeroPixelY
            , w = LevelGrid.halfPixelWidth
            , h = LevelGrid.halfPixelHeight
            }
    in
    nineSlice shake MenuSlice destinationRect oldCmds


type SliceKind
    = MenuSlice


nineSlice : Shake -> SliceKind -> Sized ignored -> CommandRecords -> CommandRecords
nineSlice shake kind { x, y, w, h } oldCmds =
    -- FIXME draw nine slice with text labels based upon how many menu entries there are
    -- once we have confirmed this gets drawn
    oldCmds
        -- ~ |> Array.push
        -- ~ (SpriteIndex 1
        -- ~ |> CommandRecord.drawSprite shake { x = x, y = y }
        -- ~ )
        |> Array.push
            (CommandRecord.drawSpriteSized
                shake
                { x = x
                , y = y
                , w = W (2 * LevelGrid.widthScale)
                , h = H (2 * LevelGrid.heightScale)
                }
                { spriteX = 0
                , spriteY = 48
                , spriteW = 2
                , spriteH = 2
                }
            )


menu : State -> CommandRecords -> CommandRecords
menu ({ shake, selection } as state_) oldCmds =
    case selection of
        SelectUnit ->
            oldCmds

        SelectUnitMenu { unitAt } ->
            unitMenu unitAt state_ oldCmds

        SelectMove { unitAt } ->
            tileOverlaysCenteredAt unitAt state_ oldCmds
