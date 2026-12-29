module Game exposing (..)

import Random exposing (Generator, Seed)


type HP
    = HP Int


type SpriteIndex
    = SpriteIndex Int


type Outcome
    = Loss
    | Win


type X
    = X Float


type Y
    = Y Float


type alias Located a =
    { a | x : X, y : Y }


type W
    = W Float


type H
    = H Float



-- so far, everything with a size also has a location, all the time.


type alias Sized a =
    { a | x : X, y : Y, w : W, h : H }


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
