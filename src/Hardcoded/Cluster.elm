module Hardcoded.Cluster exposing (..)

import Polygon exposing (..)
import Svg exposing (Svg)
import Util exposing (..)


type alias Cluster =
    { render : List Polygon, topLeft : Point, bottomRight : Point }


asShape : List Polygon -> Cluster
asShape polygons =
    let
        points =
            polygons |> List.concatMap asPoints

        xmin =
            List.minimum (points |> List.map (\p -> p.x)) |> Maybe.withDefault 0

        xmax =
            List.maximum (points |> List.map (\p -> p.x)) |> Maybe.withDefault 0

        ymin =
            List.minimum (points |> List.map (\p -> p.y)) |> Maybe.withDefault 0

        ymax =
            List.maximum (points |> List.map (\p -> p.y)) |> Maybe.withDefault 0
    in
    { render = polygons, topLeft = { x = xmin, y = ymin }, bottomRight = { x = xmax, y = ymax } }


renderShape : Cluster -> Float -> Point -> List Color -> List (Svg msg)
renderShape { render, topLeft, bottomRight } size origin colors =
    let
        leftPoint =
            topLeft |> mul size |> add origin

        rightPoint =
            bottomRight |> mul size |> add origin

        leftBound =
            { x = 0, y = 0 }

        rightBound =
            { x = 800, y = 800 }
    in
    if before leftBound rightPoint || after rightBound leftPoint then
        []

    else
        List.map2 (\poly color -> polygonSvg poly size origin color 2) render colors
