module Pixel.H exposing (..)


type H
    = H Float


fromInt : Int -> H
fromInt =
    toFloat >> H


subtract : H -> H -> H
subtract subtrahend minuend =
    case ( subtrahend, minuend ) of
        ( H s, H m ) ->
            H (m - s)


times : Float -> H -> H
times multiplicand height =
    case height of
        H h ->
            H (h * multiplicand)
