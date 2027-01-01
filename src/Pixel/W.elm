module Pixel.W exposing (..)


type W
    = W Float


fromInt : Int -> W
fromInt =
    toFloat >> W


subtract : W -> W -> W
subtract minuend subtrahend =
    case ( minuend, subtrahend ) of
        ( W m, W s ) ->
            W ((-) m s)


times : Float -> W -> W
times multiplicand width =
    case width of
        W w ->
            W (w * multiplicand)
