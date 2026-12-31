module Pixel.Pixel exposing (..)

import Pixel.H as H exposing (H(..))
import Pixel.W as W exposing (W(..))
import Pixel.X as X exposing (X(..))
import Pixel.Y as Y exposing (Y(..))


type alias Located a =
    { a | x : X, y : Y }



-- so far, everything with a size also has a location, all the time.


type alias Sized a =
    { a | x : X, y : Y, w : W, h : H }
