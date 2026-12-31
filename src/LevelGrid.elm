module LevelGrid exposing (..)

import Pixel.H as H exposing (H(..))
import Pixel.Pixel exposing (Located)
import Pixel.W as W exposing (W(..))
import Pixel.X as X exposing (X(..))
import Pixel.Y as Y exposing (Y(..))
import Random exposing (Generator, Seed)


widthScale =
    4


heightScale =
    widthScale


spritesheetWidthInTiles =
    32


spriteTileWidth =
    16


spriteTileHeight =
    spriteTileWidth


tileWidth =
    W (spriteTileWidth * widthScale)


tileHeight =
    H (spriteTileHeight * heightScale)


tilesPerSide =
    10


tileCount =
    tilesPerSide * tilesPerSide


zeroPixelX =
    X 0


zeroPixelY =
    Y 0


pixelWidth =
    W.times tilesPerSide tileWidth


pixelHeight =
    H.times tilesPerSide tileHeight


halfPixelWidth =
    case pixelWidth of
        W w ->
            W (w / 2)


halfPixelHeight =
    case pixelHeight of
        H h ->
            H (h / 2)


halfPixelX =
    case ( zeroPixelX, halfPixelWidth ) of
        ( X x, W w ) ->
            X (x + w)


halfPixelY =
    case ( zeroPixelY, halfPixelHeight ) of
        ( Y y, H h ) ->
            Y (y + h)



-- Position is the one-dimensional tile position of something on the map
-- The type should only ever hold values inside [0, Numtiles - 1].


type alias Position =
    Int



{- Expects a number in [0, 1) -}


fractionToPosition : Float -> Position
fractionToPosition fraction =
    (fraction * tilesPerSide) |> Basics.floor



{- Expects a number in [0, tilesPerSide) -}


positionToFraction : Position -> Float
positionToFraction position =
    Basics.toFloat position / tilesPerSide


type XPos
    = XPos Position


onLeftSide : XPos -> Bool
onLeftSide xPos =
    case xPos of
        XPos x ->
            positionToFraction x < 0.5


moveX dx xx =
    case xx of
        XPos x ->
            case dx of
                DX0 ->
                    XPos x

                DX1 ->
                    x + 1 |> XPos

                DXm1 ->
                    x - 1 |> XPos


type YPos
    = YPos Position


zeroY =
    YPos 0


moveY dy yy =
    case yy of
        YPos y ->
            case dy of
                DY0 ->
                    YPos y

                DY1 ->
                    y + 1 |> YPos

                DYm1 ->
                    y - 1 |> YPos


type alias Positioned a =
    { a | xPos : XPos, yPos : YPos }


dist : Positioned a -> Positioned b -> Int
dist tile other =
    case ( tile.xPos, tile.yPos ) of
        ( XPos tX, YPos tY ) ->
            case ( other.xPos, other.yPos ) of
                ( XPos oX, YPos oY ) ->
                    abs (tX - oX)
                        + abs (tY - oY)


plainPositioned : Positioned a -> Positioned {}
plainPositioned { xPos, yPos } =
    { xPos = xPos, yPos = yPos }


type alias XYPos =
    Positioned {}


xy : Position -> Position -> XYPos
xy x y =
    { xPos = XPos x, yPos = YPos y }


moveXY : DeltaX -> DeltaY -> XYPos -> XYPos
moveXY dx dy xy_ =
    { xPos = moveX dx xy_.xPos
    , yPos = moveY dy xy_.yPos
    }


foldXY : (XYPos -> a -> a) -> a -> a
foldXY folder initial =
    List.foldl folder initial allLocations


allLocations : List XYPos
allLocations =
    List.range 0 (tilesPerSide - 1)
        |> List.foldr
            (\y yAcc ->
                List.range 0 (tilesPerSide - 1)
                    |> List.foldr
                        (\x xAcc ->
                            { xPos = XPos x, yPos = YPos y } :: xAcc
                        )
                        yAcc
            )
            []


type DeltaX
    = DX0
    | DX1
    | DXm1


type DeltaY
    = DY0
    | DY1
    | DYm1



-- This returns the deltas from the `source` to the `target`, if both deltas exist.
-- That is, if `source` is at 2, 1 and `target` is at 1, 2 then `Just (DXm1, DY1)` will be returned.
-- As another example, if `source` is at 1, 2 and `target` is at 1, 1 then `Just (DX0, DYm1)` will be returned.


deltasFrom : { source : Positioned a, target : Positioned b } -> Maybe ( DeltaX, DeltaY )
deltasFrom { source, target } =
    case ( deltaXFrom source.xPos target.xPos, deltaYFrom source.yPos target.yPos ) of
        ( Just dx, Just dy ) ->
            Just ( dx, dy )

        _ ->
            Nothing


deltaXFrom : XPos -> XPos -> Maybe DeltaX
deltaXFrom sourceX targetX =
    case ( sourceX, targetX ) of
        ( XPos sX, XPos tX ) ->
            let
                delta =
                    tX - sX
            in
            if delta == -1 then
                Just DXm1

            else if delta == 0 then
                Just DX0

            else if delta == 1 then
                Just DX1

            else
                Nothing


deltaYFrom : YPos -> YPos -> Maybe DeltaY
deltaYFrom sourceY targetY =
    case ( sourceY, targetY ) of
        ( YPos sY, YPos tY ) ->
            let
                delta =
                    tY - sY
            in
            if delta == -1 then
                Just DYm1

            else if delta == 0 then
                Just DY0

            else if delta == 1 then
                Just DY1

            else
                Nothing


xPosToX : XPos -> X
xPosToX xPos =
    case xPos of
        XPos xP ->
            X.translate (W.times (toFloat xP) tileWidth) X.zero


yPosToY : YPos -> Y
yPosToY yPos =
    case yPos of
        YPos yP ->
            Y.translate (H.times (toFloat yP) tileHeight) Y.zero


getLocated : Positioned ignored -> Located {}
getLocated { xPos, yPos } =
    { x = xPosToX xPos
    , y = yPosToY yPos
    }


xyGen : Generator (Positioned {})
xyGen =
    let
        coordIntGen =
            tilesPerSide - 1 |> Random.int 0
    in
    Random.map2
        (\xPos yPos -> { xPos = xPos, yPos = yPos })
        (Random.map XPos coordIntGen)
        (Random.map YPos coordIntGen)


inBounds : Positioned a -> Bool
inBounds xy_ =
    case ( xy_.xPos, xy_.yPos ) of
        ( XPos x, YPos y ) ->
            x >= 0 && y >= 0 && x < tilesPerSide && y < tilesPerSide


toXYPos : Int -> Positioned {}
toXYPos index =
    { xPos =
        XPos
            (modBy tilesPerSide index)
    , yPos =
        YPos
            (index
                // tilesPerSide
            )
    }


toIndex : Positioned a -> Maybe Position
toIndex xy_ =
    if inBounds xy_ then
        Just
            (case ( xy_.xPos, xy_.yPos ) of
                ( XPos x, YPos y ) ->
                    y
                        * tilesPerSide
                        + x
            )

    else
        Nothing
