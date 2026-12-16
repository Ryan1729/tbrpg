port module Ports exposing (Colour(..), CommandRecord, CommandRecords, MouseX, MouseXY, MouseY, Sound(..), TextSpec, drawOverlay, drawSprite, drawSpriteAlpha, drawText, noCmds, onMouseMove, onMouseUp, perform, playSound, setCanvasDimensions, withNoCmd)

import Array exposing (Array)
import Game exposing (H(..), Located, Outcome(..), Shake, SpriteIndex(..), W(..), X(..), Y(..))
import Json.Decode as JD
import Json.Encode as JE
import LevelGrid
import MouseButton exposing (MouseButton)


type CommandRecord
    = CommandRecord JE.Value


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


port mouseMovePort : (JE.Value -> msg) -> Sub msg


type alias MouseXY =
    { x : MouseX, y : MouseY }


onMouseMove : (Result JD.Error MouseXY -> msg) -> Sub msg
onMouseMove mapper =
    mouseMovePort
        (mapper << JD.decodeValue (JD.map2 MouseXY (JD.field "x" JD.float) (JD.field "y" JD.float)))



{- See https://developer.mozilla.org/en-US/docs/Web/API/MouseEvent/button -}


type alias MouseEnum =
    Int


port mouseUpPort : (MouseEnum -> msg) -> Sub msg


onMouseUp : (MouseButton -> msg) -> Sub msg
onMouseUp mapper =
    mouseUpPort
        (mapper
            << (\enum ->
                    case enum of
                        0 ->
                            MouseButton.Main

                        1 ->
                            MouseButton.Auxiliary

                        2 ->
                            MouseButton.Secondary

                        3 ->
                            MouseButton.Fourth

                        4 ->
                            MouseButton.Fifth

                        _ ->
                            MouseButton.Unknown
               )
        )


port platform : Array JE.Value -> Cmd msg


perform : Array CommandRecord -> Cmd msg
perform records =
    Array.map
        (\cr ->
            case cr of
                CommandRecord v ->
                    v
        )
        records
        |> platform


drawSprite : Shake -> Located a -> SpriteIndex -> CommandRecord
drawSprite =
    drawSpriteAlpha 1.0


drawSpriteAlpha : Float -> Shake -> Located a -> SpriteIndex -> CommandRecord
drawSpriteAlpha alpha shake { x, y } spriteIndex =
    JE.object
        [ ( "kind", JE.string "drawSprite" )
        , ( "alpha"
          , JE.float alpha
          )
        , ( "sprite"
          , case spriteIndex of
                SpriteIndex sprite ->
                    JE.int sprite
          )
        , ( "x"
          , case ( x, shake.x ) of
                ( X bareX, X sX ) ->
                    JE.float (bareX * LevelGrid.tileSize + sX)
          )
        , ( "y"
          , case ( y, shake.y ) of
                ( Y bareY, Y sY ) ->
                    JE.float (bareY * LevelGrid.tileSize + sY)
          )
        , ( "tileSize"
          , JE.float LevelGrid.tileSize
          )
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
