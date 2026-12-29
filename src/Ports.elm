port module Ports exposing (onMouseMove, onMouseUp, perform)

import Array exposing (Array)
import CommandRecord exposing (CommandRecord, MouseEnum, MouseXY)
import Json.Decode as JD
import Json.Encode as JE
import MouseButton exposing (MouseButton)



-- TODO? Combine these input ports?


port mouseMovePort : (JE.Value -> msg) -> Sub msg


onMouseMove : (Result JD.Error MouseXY -> msg) -> Sub msg
onMouseMove mapper =
    mouseMovePort
        (mapper << JD.decodeValue (JD.map2 MouseXY (JD.field "x" JD.float) (JD.field "y" JD.float)))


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
        CommandRecord.toJE
        records
        |> platform
