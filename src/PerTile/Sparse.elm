module PerTile.Sparse exposing (GetError, RemoveError, Sparse, empty, fold, fromList, get, remove, set)

import Dict exposing (Dict)
import LevelGrid exposing (Positioned, toIndex, toXYPos)


type Sparse a
    = Sparse (Dict Int a)


empty : Sparse a
empty =
    Sparse Dict.empty


fromList : List ( Positioned {}, a ) -> Sparse a
fromList =
    List.foldl
        (\( xy, value ) acc ->
            case toIndex xy of
                Nothing ->
                    acc

                Just i ->
                    Dict.insert i value acc
        )
        Dict.empty
        >> Sparse


type GetError
    = Missing
    | BadIndex


get : Sparse element -> Positioned {} -> Result GetError element
get sparse xy =
    case sparse of
        Sparse s ->
            case toIndex xy of
                Nothing ->
                    Err BadIndex

                Just i ->
                    Dict.get i s
                        |> Result.fromMaybe Missing


set : Positioned {} -> element -> Sparse element -> Sparse element
set xy element sparse =
    case toIndex xy of
        Nothing ->
            sparse

        Just i ->
            case sparse of
                Sparse s ->
                    Dict.insert i element s |> Sparse


fold : (Positioned {} -> element -> b -> b) -> b -> Sparse element -> b
fold updater initial sparse =
    case sparse of
        Sparse s ->
            Dict.foldl (\i element acc -> updater (toXYPos i) element acc) initial s


type alias RemoveError =
    GetError


remove : Positioned {} -> Sparse element -> Result RemoveError (Sparse element)
remove xy sparse =
    case sparse of
        Sparse s ->
            case toIndex xy of
                Nothing ->
                    Err BadIndex

                Just i ->
                    if Dict.member i s then
                        Dict.remove i s |> Sparse |> Ok

                    else
                        Err Missing
