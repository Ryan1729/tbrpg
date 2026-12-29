module CommandRecord exposing (Colour(..), CommandRecord, CommandRecords, MouseEnum, MouseX, MouseXY, MouseY, Sound(..), TextSpec, drawOverlay, drawSprite, drawSpriteAlpha, drawText, noCmds, playSound, setCanvasDimensions, toJE, withNoCmd)

import Array exposing (Array)
import Game exposing (H(..), Located, Outcome(..), Shake, SpriteIndex(..), W(..), X(..), Y(..))
import Json.Decode as JD
import Json.Encode as JE
import LevelGrid
import MouseButton exposing (MouseButton)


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
        destinationX =
            case ( x, shake.x ) of
                ( X bareX, X sX ) ->
                    JE.float (bareX * LevelGrid.tileSize + sX)

        destinationY =
            case ( y, shake.y ) of
                ( Y bareY, Y sY ) ->
                    JE.float (bareY * LevelGrid.tileSize + sY)

        spritesheetWidthInTiles =
            32

        spriteTileWidth =
            16

        spriteTileHeight =
            spriteTileWidth

        sprite =
            case spriteIndex of
                SpriteIndex s ->
                    s

        spriteTileX =
            Basics.remainderBy spritesheetWidthInTiles sprite

        spriteTileY =
            sprite // spritesheetWidthInTiles

        sourceX =
            spriteTileX * spriteTileWidth

        sourceY =
            spriteTileY * spriteTileHeight
    in
    JE.object
        [ ( "kind", JE.string "drawSprite" )
        , ( "alpha"
          , JE.float alpha
          )
        , ( "sourceX", JE.int sourceX )
        , ( "sourceY", JE.int sourceY )
        , ( "sourceW", JE.int spriteTileWidth )
        , ( "sourceH", JE.int spriteTileHeight )
        , ( "destinationX", destinationX )
        , ( "destinationY", destinationY )
        , ( "destinationW", JE.int LevelGrid.tileSize )
        , ( "destinationH", JE.int LevelGrid.tileSize )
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
