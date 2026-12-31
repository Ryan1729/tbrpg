module Pixel.X exposing (..)

import Pixel.W exposing (W(..))


type X
    = X Float


zero : X
zero =
    X 0


translate : W -> X -> X
translate width x =
    case ( width, x ) of
        ( W w, X x_ ) ->
            X (x_ + w)
