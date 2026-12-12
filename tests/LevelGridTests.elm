module LevelGridTests exposing (..)

import Array
import LevelGrid exposing (fractionToPosition)
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "The LevelGrid module" [
        describe "fractionToPosition" [
            test "works on these known cases" <| \_ ->
                let
                    expect input expected = 
                        \_ -> Expect.equal expected (fractionToPosition input)
                in
                ()
                    |> Expect.all
                        [ expect 0 0
                        , expect 0.05 0
                        , expect 0.15 1
                        , expect 0.24 2
                        ]
        ]
    ]
