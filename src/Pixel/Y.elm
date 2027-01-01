module Pixel.Y exposing (..)

import Pixel.H exposing (H(..))


type Y
    = Y Float


zero : Y
zero =
    Y 0


increment : Y -> Y
increment y =
    case y of
        Y y_ ->
            Y (y_ + 1)


translate : H -> Y -> Y
translate height y =
    case ( height, y ) of
        ( H h, Y y_ ) ->
            Y (y_ + h)


subtract : Y -> Y -> Y
subtract minuend subtrahend =
    case ( minuend, subtrahend ) of
        ( Y m, Y s ) ->
            Y ((-) m s)


lt : Y -> Y -> Bool
lt lhs rhs =
    case ( lhs, rhs ) of
        ( Y l, Y r ) ->
            (<) l r


min : Y -> Y -> Y
min lhs rhs =
    case ( lhs, rhs ) of
        ( Y l, Y r ) ->
            Y (Basics.min l r)
