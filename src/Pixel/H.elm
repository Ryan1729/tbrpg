module Pixel.H exposing (..)


type H
    = H Float


fromInt : Int -> H
fromInt =
    toFloat >> H


subtract : H -> H -> H
subtract minuend subtrahend =
    case ( minuend, subtrahend ) of
        ( H m, H s ) ->
            H ((-) m s)


times : Float -> H -> H
times multiplicand height =
    case height of
        H h ->
            H (h * multiplicand)
