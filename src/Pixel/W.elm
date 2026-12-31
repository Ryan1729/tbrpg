module Pixel.W exposing (..)


type W
    = W Float


fromInt : Int -> W
fromInt =
    toFloat >> W


subtract : W -> W -> W
subtract subtrahend minuend =
    case ( subtrahend, minuend ) of
        ( W s, W m ) ->
            W (m - s)


times : Float -> W -> W
times multiplicand width =
    case width of
        W w ->
            W (w * multiplicand)
