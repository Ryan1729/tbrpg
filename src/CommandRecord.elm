module CommandRecord exposing (Colour(..), CommandRecord, CommandRecords, MouseEnum, MouseX, MouseXY, MouseY, Sound(..), SpriteH, SpriteW, SpriteX, SpriteXY, SpriteY, TextSpec, drawOverlay, drawSprite, drawSpriteAlpha, drawSpriteCustom, drawSpriteSized, drawText, noCmds, playSound, setCanvasDimensions, toJE, withNoCmd)

import Array exposing (Array)
import Game exposing (Outcome(..), Shake, SpriteIndex(..))
import Json.Decode as JD
import Json.Encode as JE
import LevelGrid
import MouseButton exposing (MouseButton)
import Pixel.H exposing (H(..))
import Pixel.Pixel exposing (Located, Sized)
import Pixel.W exposing (W(..))
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))


type CommandRecord
    = CommandRecord JE.Value


toJE : CommandRecord -> JE.Value
toJE cr =
    -- TODO? Move the JE stuff to the Ports module, and make CommandRecord
    -- a non-opaque type?
    case cr of
        CommandRecord v ->
            v


type alias CommandRecords =
    Array CommandRecord


noCmds : CommandRecords
noCmds =
    Array.empty


withNoCmd : a -> ( a, CommandRecords )
withNoCmd a =
    ( a, noCmds )


type alias MouseX =
    Float


type alias MouseY =
    Float


type alias MouseXY =
    { x : MouseX, y : MouseY }



{- See https://developer.mozilla.org/en-US/docs/Web/API/MouseEvent/button -}


type alias MouseEnum =
    Int


drawSprite : Shake -> Located a -> SpriteIndex -> CommandRecord
drawSprite =
    drawSpriteAlpha 1.0


drawSpriteAlpha : Float -> Shake -> Located a -> SpriteIndex -> CommandRecord
drawSpriteAlpha alpha shake { x, y } spriteIndex =
    let
        sprite =
            case spriteIndex of
                SpriteIndex s ->
                    s

        spriteTileX =
            Basics.remainderBy LevelGrid.spritesheetWidthInTiles sprite

        spriteTileY =
            sprite // LevelGrid.spritesheetWidthInTiles

        sourceX =
            spriteTileX * LevelGrid.spriteTileWidth

        sourceY =
            spriteTileY * LevelGrid.spriteTileHeight

        destinationW =
            LevelGrid.tileWidth

        destinationH =
            LevelGrid.tileHeight

        destinationX =
            case ( x, destinationW ) of
                ( X bareX, W w ) ->
                    X (bareX * w)

        destinationY =
            case ( y, destinationH ) of
                ( Y bareY, H h ) ->
                    Y (bareY * h)
    in
    drawSpriteCustom
        alpha
        shake
        { x = x, y = y, w = LevelGrid.tileWidth, h = LevelGrid.tileHeight }
        { spriteX = sourceX, spriteY = sourceY, spriteW = LevelGrid.spriteTileWidth, spriteH = LevelGrid.spriteTileHeight }


type alias SpriteX =
    Int


type alias SpriteY =
    Int


type alias SpriteW =
    Int


type alias SpriteH =
    Int


type alias SpriteXY =
    { spriteX : SpriteX
    , spriteY : SpriteY
    }


type alias SpriteRect =
    { spriteX : SpriteX
    , spriteY : SpriteY
    , spriteW : SpriteW
    , spriteH : SpriteH
    }


drawSpriteSized : Shake -> Sized ignored -> SpriteRect -> CommandRecord
drawSpriteSized =
    drawSpriteCustom 1.0


drawSpriteCustom : Float -> Shake -> Sized ignored -> SpriteRect -> CommandRecord
drawSpriteCustom alpha shake { x, y, w, h } { spriteX, spriteY, spriteW, spriteH } =
    let
        destinationX =
            case ( x, shake.x ) of
                ( X bareX, X sX ) ->
                    JE.float (bareX + sX)

        destinationY =
            case ( y, shake.y ) of
                ( Y bareY, Y sY ) ->
                    JE.float (bareY + sY)

        destinationW =
            case w of
                W width ->
                    JE.float width

        destinationH =
            case h of
                H height ->
                    JE.float height
    in
    JE.object
        [ ( "kind", JE.string "drawSprite" )
        , ( "alpha"
          , JE.float alpha
          )
        , ( "sourceX", JE.int spriteX )
        , ( "sourceY", JE.int spriteY )
        , ( "sourceW", JE.int spriteW )
        , ( "sourceH", JE.int spriteH )
        , ( "destinationX", destinationX )
        , ( "destinationY", destinationY )
        , ( "destinationW", destinationW )
        , ( "destinationH", destinationH )
        ]
        |> CommandRecord


drawOverlay : CommandRecord
drawOverlay =
    JE.object
        [ ( "kind", JE.string "drawOverlay" ) ]
        |> CommandRecord


type Colour
    = White
    | Violet
    | Aqua


type alias TextSpec =
    { text : String
    , size : Int
    , centered : Bool
    , y : Y
    , colour : Colour
    }


drawText : TextSpec -> CommandRecord
drawText { text, size, centered, y, colour } =
    case y of
        Y textY ->
            JE.object
                [ ( "kind", JE.string "drawText" )
                , ( "text", JE.string text )
                , ( "size", JE.int size )
                , ( "centered", JE.bool centered )
                , ( "textY", JE.float textY )
                , ( "colour"
                  , JE.string
                        (case colour of
                            White ->
                                "white"

                            Violet ->
                                "violet"

                            Aqua ->
                                "aqua"
                        )
                  )
                ]
                |> CommandRecord


setCanvasDimensions : ( W, H ) -> CommandRecord
setCanvasDimensions dimensions =
    case dimensions of
        ( W w, H h ) ->
            JE.object
                [ ( "kind", JE.string "setCanvasDimensions" )
                , ( "w"
                  , JE.float w
                  )
                , ( "h"
                  , JE.float h
                  )
                ]
                |> CommandRecord


type Sound
    = Treasure


playSound : Sound -> CommandRecord
playSound sound =
    let
        soundName =
            case sound of
                Treasure ->
                    "treasure"
    in
    JE.object
        [ ( "kind", JE.string "playSound" )
        , ( "soundName"
          , JE.string soundName
          )
        ]
        |> CommandRecord
