module PerTile.DenseTests exposing (..)

import Array
import PerTile.Dense exposing (fromArray, toArray)
import Expect
import LevelGrid
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "The PerTile.Dense module" [
        describe "fromArray" [
            test "has no defaults in this basic case" <| \_ ->
                fromArray -1 (Array.initialize LevelGrid.tileCount identity)
                |> toArray
                -- count the negative values
                |> Array.foldl (\n acc -> if n < 0 then acc + 1 else acc) 0
                |> Expect.equal 0
        ]
    ]
