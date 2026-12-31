module Game exposing (..)

import Pixel.H exposing (H(..))
import Pixel.W exposing (W(..))
import Pixel.X exposing (X(..))
import Pixel.Y exposing (Y(..))
import Random exposing (Generator, Seed)


type HP
    = HP Int


type SpriteIndex
    = SpriteIndex Int


type Outcome
    = Loss
    | Win


type alias Shake =
    { amount : Int
    , x : X
    , y : Y
    }


screenShake : Shake -> Generator Shake
screenShake { amount, x, y } =
    case ( x, y ) of
        ( X bareX, Y bareY ) ->
            Random.float 0 (2 * pi)
                |> Random.map
                    (\shakeAngle ->
                        let
                            newAmount =
                                if amount > 0 then
                                    amount - 1

                                else
                                    0
                        in
                        { amount = newAmount
                        , x = round (cos shakeAngle * toFloat newAmount) |> toFloat |> X
                        , y = round (sin shakeAngle * toFloat newAmount) |> toFloat |> Y
                        }
                    )
