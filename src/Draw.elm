module Draw exposing (mouseXYToPosition, state, title)

import Array exposing (Array)
import Browser
import Browser.Events
import CommandRecord exposing (Colour(..), CommandRecords, MouseX, MouseXY, MouseY, Sound(..), SpriteH, SpriteW, SpriteX, SpriteXY, SpriteY, TextSpec, noCmds, withNoCmd)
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
import Pixel.X as X exposing (X(..))
import Pixel.Y as Y exposing (Y(..))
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
    -- FIXME draw nine slice with text labels based upon how many menu entries there are
    nineSlice shake MenuSlice destinationRect oldCmds


type SliceKind
    = MenuSlice


type alias Slices =
    { -- Top left point on the rect that makes up the top left corner of the sprite.
      topLeft : SpriteXY

    -- Top left point on the rect that makes up the top right corner of the sprite.
    , topRight : SpriteXY

    -- Top left point on the rect that makes up the bottom left corner of the sprite.
    , bottomLeft : SpriteXY

    -- Top left point on the rect that makes up the bottom right corner of the sprite.
    , bottomRight : SpriteXY

    -- Top left point on the rect that makes up the middle of the sprite.
    , middle : SpriteXY

    -- Top left point on the rect that makes up the top edge of the sprite.
    , top : SpriteXY

    -- Top left point on the rect that makes up the left edge of the sprite.
    , left : SpriteXY

    -- Top left point on the rect that makes up the right edge of the sprite.
    , right : SpriteXY

    -- Top left point on the rect that makes up the bottom edge of the sprite.
    , bottom : SpriteXY
    }


nineSlice : Shake -> SliceKind -> Sized ignored -> CommandRecords -> CommandRecords
nineSlice shake kind { x, y, w, h } oldCmds =
    let
        edgeW : SpriteW
        edgeW =
            2

        edgeH : SpriteH
        edgeH =
            2

        centerW : SpriteW
        centerW =
            LevelGrid.spriteTileWidth - (edgeW * 2)

        centerH : SpriteH
        centerH =
            LevelGrid.spriteTileHeight - (edgeH * 2)

        -- ~ // Could also use a pair of opposite corners, though that makes things slightly less clear
        -- ~ macro_rules! slices_from_corners {
        -- ~ (
        -- ~ $topLeft: expr,
        -- ~ $topRight: expr,
        -- ~ $bottomLeft: expr,
        -- ~ $bottomRight: expr,
        -- ~ ) => ({
        -- ~ let topLeft: sprite::XY<BaseUI> = $topLeft;
        -- ~ let topRight: sprite::XY<BaseUI> = $topRight;
        -- ~ let bottomLeft: sprite::XY<BaseUI> = $bottomLeft;
        -- ~ let bottomRight: sprite::XY<BaseUI> = $bottomRight;
        -- ~ let middle: sprite::XY<BaseUI> = sprite::XY::<BaseUI> {
        -- ~ x: topLeft.x + edge_wh.w,
        -- ~ y: topLeft.y + edge_wh.h,
        -- ~ };
        -- ~ let top: sprite::XY<BaseUI> = sprite::XY::<BaseUI> {
        -- ~ x: middle.x,
        -- ~ y: topLeft.y,
        -- ~ };
        -- ~ let left: sprite::XY<BaseUI> = sprite::XY::<BaseUI> {
        -- ~ x: topLeft.x,
        -- ~ y: middle.y,
        -- ~ };
        -- ~ let right: sprite::XY<BaseUI> = sprite::XY::<BaseUI> {
        -- ~ x: topRight.x,
        -- ~ y: middle.y,
        -- ~ };
        -- ~ let bottom: sprite::XY<BaseUI> = sprite::XY::<BaseUI> {
        -- ~ x: top.x,
        -- ~ y: bottomLeft.y,
        -- ~ };
        -- ~ Slices {
        -- ~ topLeft,
        -- ~ topRight,
        -- ~ bottomLeft,
        -- ~ bottomRight,
        -- ~ middle,
        -- ~ top,
        -- ~ left,
        -- ~ right,
        -- ~ bottom,
        -- ~ }
        -- ~ })
        -- ~ }
        -- ~ // TODO? Is it worth caching this spec math across frames?
        -- ~ let talking_slices = slices_from_corners!(
        -- ~ sprite::XY::<BaseUI> {
        -- ~ x: sprite::x::<BaseUI>(0),
        -- ~ y: sprite::y::<BaseUI>(0) + spec.tile().h,
        -- ~ },
        -- ~ sprite::XY::<BaseUI> {
        -- ~ x: sprite::x::<BaseUI>(0) + edge_wh.w + center_wh.w,
        -- ~ y: sprite::y::<BaseUI>(0) + spec.tile().h,
        -- ~ },
        -- ~ sprite::XY::<BaseUI> {
        -- ~ x: sprite::x::<BaseUI>(0),
        -- ~ y: sprite::y::<BaseUI>(0) + spec.tile().h + edge_wh.h + center_wh.h,
        -- ~ },
        -- ~ sprite::XY::<BaseUI> {
        -- ~ x: sprite::x::<BaseUI>(0) + edge_wh.w + center_wh.w,
        -- ~ y: sprite::y::<BaseUI>(0) + spec.tile().h + edge_wh.h + center_wh.h,
        -- ~ },
        -- ~ );
        slices : Slices
        slices =
            case kind of
                MenuSlice ->
                    let
                        topLeft =
                            { spriteX = 0, spriteY = 48 }

                        topRight =
                            { spriteX = 0 + LevelGrid.spriteTileWidth - edgeW, spriteY = 48 }

                        bottomLeft =
                            { spriteX = 0, spriteY = 48 + LevelGrid.spriteTileHeight - edgeH }

                        bottomRight =
                            { spriteX = 0 + LevelGrid.spriteTileWidth - edgeW, spriteY = 48 + LevelGrid.spriteTileHeight - edgeH }

                        middle =
                            { spriteX = 0 + edgeW, spriteY = 48 + edgeH }

                        top =
                            { spriteX = middle.spriteX, spriteY = topLeft.spriteY }
                    in
                    { topLeft = topLeft
                    , topRight = topRight
                    , bottomLeft = bottomLeft
                    , bottomRight = bottomRight
                    , middle = middle
                    , top = top
                    , left = { spriteX = topLeft.spriteX, spriteY = middle.spriteY }
                    , right = { spriteX = topRight.spriteX, spriteY = middle.spriteY }
                    , bottom = { spriteX = top.spriteX, spriteY = bottomLeft.spriteY }
                    }

        afterLeftCorner : X
        afterLeftCorner =
            X.translate (W.fromInt edgeW) x

        beforeRightCorner : X
        beforeRightCorner =
            X.translate
                (W.subtract
                    w
                    (W.fromInt (edgeW * LevelGrid.widthScale))
                )
                x

        belowTopCorner : Y
        belowTopCorner =
            Y.translate (H.fromInt edgeH) y

        aboveBottomCorner : Y
        aboveBottomCorner =
            Y.translate (H.subtract h (H.fromInt (edgeH * LevelGrid.heightScale))) y

        push : SpriteXY -> X -> Y -> SpriteW -> SpriteH -> CommandRecords -> CommandRecords
        push { spriteX, spriteY } xIn yIn sw sh =
            Array.push
                (CommandRecord.drawSpriteSized
                    shake
                    { x = xIn
                    , y = yIn
                    , w = W.fromInt (sw * LevelGrid.widthScale)
                    , h = H.fromInt (sh * LevelGrid.heightScale)
                    }
                    { spriteX = spriteX
                    , spriteY = spriteY
                    , spriteW = sw
                    , spriteH = sh
                    }
                )

        drawDAndFStep : Y -> CommandRecords -> CommandRecords
        drawDAndFStep fillY cmds =
            let
                remainingY =
                    min
                        centerH
                        (case Y.subtract aboveBottomCorner fillY of
                            Y y_ ->
                                Basics.round y_
                        )
            in
            cmds
                |> push slices.left x fillY edgeW remainingY
                |> push slices.right beforeRightCorner fillY edgeW remainingY

        -- ~ stepBy : comparable -> ( comparable, comparable ) -> (comparable -> accumulator -> accumulator) -> accumulator -> accumulator
        -- ~ stepBy by ( minimum, pastMaximum ) updater acc =
        -- ~ if Y.lt start stop then
        -- ~ updater minimum acc
        -- ~ |> stepBy by
        -- ~ ( minimum, pastMaximum )
        -- ~ updater
        -- ~ (Y.translate (H.fromInt centerH) start)
        -- ~ stop
        -- ~ else
        -- ~ acc
        -- TODO abstract this into something we can use for the other parts
        drawDAndF : Y -> Y -> CommandRecords -> CommandRecords
        drawDAndF start stop cmds =
            if Y.lt start stop then
                drawDAndFStep start cmds
                    |> drawDAndF (Y.translate (H.fromInt centerH) start) stop

            else
                cmds
    in
    {-
       ABBBC
       DEEEF
       DEEEF
       GHHHI
    -}
    oldCmds
        -- Draw E
        -- ~ |> stepBy (...)
        -- Draw D and F
        |> drawDAndF belowTopCorner
            (Y.translate (H.fromInt -centerH) aboveBottomCorner)
        -- Draw A
        |> push slices.topLeft x y edgeW edgeH
        -- Draw C
        |> push slices.topRight beforeRightCorner y edgeW edgeH
        -- Draw G
        |> push slices.bottomLeft x aboveBottomCorner edgeW edgeH
        -- Draw I
        |> push slices.bottomRight beforeRightCorner aboveBottomCorner edgeW edgeH



-- ~ for fill_y in (belowTopCorner.get()..aboveBottomCorner.get()).step_by(center_wh.h.get() as _).map(unscaled::Y) {
-- ~ for fill_x in (afterLeftCorner.get()..beforeRightCorner.get()).step_by(center_wh.w.get() as _).map(unscaled::X) {
-- ~ commands.sspr_overridable(
-- ~ slices.middle.apply(&commands.ui_spec),
-- ~ unscaled::Rect {
-- ~ x: fill_x,
-- ~ y: fill_y,
-- ~ // Clamp these values so we don't draw past the edge.
-- ~ w: core::cmp::min(center_wh.w, beforeRightCorner - fill_x),
-- ~ h: core::cmp::min(center_wh.h, aboveBottomCorner - fill_y),
-- ~ },
-- ~ override_colour
-- ~ );
-- ~ }
-- ~ }
-- ~ // Draw B and H
-- ~ for fill_x in (afterLeftCorner.get()..beforeRightCorner.get()).step_by(center_wh.w.get() as _).map(unscaled::X) {
-- ~ commands.sspr_overridable(
-- ~ slices.top.apply(&commands.ui_spec),
-- ~ unscaled::Rect {
-- ~ x: fill_x,
-- ~ y,
-- ~ // Clamp this value so we don't draw past the edge.
-- ~ w: core::cmp::min(center_wh.w, beforeRightCorner - fill_x),
-- ~ h: edge_wh.h,
-- ~ },
-- ~ override_colour
-- ~ );
-- ~ commands.sspr_overridable(
-- ~ slices.bottom.apply(&commands.ui_spec),
-- ~ unscaled::Rect {
-- ~ x: fill_x,
-- ~ y: aboveBottomCorner,
-- ~ // Clamp this value so we don't draw past the edge.
-- ~ w: core::cmp::min(center_wh.w, beforeRightCorner - fill_x),
-- ~ h: edge_wh.h,
-- ~ },
-- ~ override_colour
-- ~ );
-- ~ }
-- ~ // Draw D and F
-- ~ for fill_y in (belowTopCorner.get()..aboveBottomCorner.get()).step_by(center_wh.h.get() as _).map(unscaled::Y) {
-- ~ commands.sspr_overridable(
-- ~ slices.left.apply(&commands.ui_spec),
-- ~ unscaled::Rect {
-- ~ x,
-- ~ y: fill_y,
-- ~ // Clamp this value so we don't draw past the edge.
-- ~ w: edge_wh.w,
-- ~ h: core::cmp::min(center_wh.h, aboveBottomCorner - fill_y),
-- ~ },
-- ~ override_colour
-- ~ );
-- ~ commands.sspr_overridable(
-- ~ slices.right.apply(&commands.ui_spec),
-- ~ unscaled::Rect {
-- ~ x: beforeRightCorner,
-- ~ y: fill_y,
-- ~ // Clamp this value so we don't draw past the edge.
-- ~ w: edge_wh.w,
-- ~ h: core::cmp::min(center_wh.h, aboveBottomCorner - fill_y),
-- ~ },
-- ~ override_colour
-- ~ );
-- ~ }


menu : State -> CommandRecords -> CommandRecords
menu ({ shake, selection } as state_) oldCmds =
    case selection of
        SelectUnit ->
            oldCmds

        SelectUnitMenu { unitAt } ->
            unitMenu unitAt state_ oldCmds

        SelectMove { unitAt } ->
            tileOverlaysCenteredAt unitAt state_ oldCmds
