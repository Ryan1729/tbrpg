module Pixel.H exposing (..)


type H
    = H Float


times : Float -> H -> H
times multiplicand height =
    case height of
        H h ->
            H (h * multiplicand)
