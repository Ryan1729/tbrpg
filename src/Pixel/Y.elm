module Pixel.Y exposing (..)

import Pixel.H exposing (H(..))


type Y
    = Y Float


zero : Y
zero =
    Y 0


translate : H -> Y -> Y
translate height y =
    case ( height, y ) of
        ( H h, Y y_ ) ->
            Y (y_ + h)
