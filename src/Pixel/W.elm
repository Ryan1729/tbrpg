module Pixel.W exposing (..)


type W
    = W Float


times : Float -> W -> W
times multiplicand width =
    case width of
        W w ->
            W (w * multiplicand)
