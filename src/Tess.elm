module Tess exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Svg exposing (Svg)
import Util exposing (..)


type alias Tess =
    { rules : List Rule
    , open : List Shape
    , closed : List Shape
    , size : Float
    , start : Point
    , margin : ( Float, Float )
    }


t : Tess
t =
    { rules = [], open = [], closed = [], size = 30, start = { x = 0.5, y = 0.5 }, margin = ( 0, 0 ) }



-- debugTess : Tess -> Bool -> List (Svg msg)
-- debugTess { open, closed, size } _ =
--     (Debug.log "closed: " closed |> List.map rescale |> List.map (\p -> debugPolygonSvg p.poly size { x = 0, y = 0 } p.col 2))
--         ++ (Debug.log "open: " open |> List.map rescale |> List.map (\p -> polygonSvg p.poly size { x = 0, y = 0 } p.col 2))


renderTess : Tess -> Bool -> List (Svg msg)
renderTess tess animated =
    if animated then
        renderAnimatedTess tess

    else
        renderStaticTess tess


renderStaticTess : Tess -> List (Svg msg)
renderStaticTess { closed, size } =
    closed |> List.map rescale |> List.map (\p -> polygonSvg p.poly size { x = 0, y = 0 } p.col 2)



-- Debug centres
-- ++ (closed
--         |> List.map rescale
--         |> List.map
--             (\p ->
--                 pointSvg (mul size p.centre) 1 { x = 0, y = 0 } 2
--             )
--    )


renderAnimatedTess : Tess -> List (Svg msg)
renderAnimatedTess { closed, size } =
    closed
        |> List.map rescale
        |> List.indexedMap
            (\i p -> polygonAnimatedSvg p.poly size { x = 0, y = 0 } p.col 2 i (List.length closed))


modify : Tess -> Shape -> List Shape -> Tess
modify tess p rest =
    let
        adds =
            tess.rules
                |> List.filter (\rule -> not rule.subdivide)
                |> List.filter (\rule -> applies rule p)
                |> List.concatMap
                    (\rule ->
                        rule.additions
                            |> List.map
                                (\p2 ->
                                    p2
                                        |> rt rule.anchor.poly.origin
                                            (p.poly.rotation - rule.anchor.poly.rotation)
                                        |> tr p.poly.origin
                                        |> tr (neg rule.anchor.poly.origin)
                                )
                    )

        subs =
            tess.rules
                |> List.filter (\rule -> rule.subdivide)
                |> List.filter (\rule -> rule.fragment <= p.scale)
                |> List.filter (\rule -> applies rule p)
                |> List.concatMap
                    (\rule ->
                        rule.additions
                            |> List.map
                                (\p2 ->
                                    p2
                                        |> sc (p.scale / rule.anchor.scale)
                                        |> rt rule.anchor.poly.origin
                                            (p.poly.rotation - rule.anchor.poly.rotation)
                                        |> tr p.poly.origin
                                        |> tr (neg rule.anchor.poly.origin)
                                )
                    )
    in
    { tess
        | open = subs ++ rest ++ adds
        , closed =
            if List.isEmpty subs then
                p :: tess.closed

            else
                tess.closed
    }


hugePoly : Shape -> ( Point, Point ) -> Bool
hugePoly p ( b1, b2 ) =
    b2.y < p.scale


step : Tess -> ( Point, Point ) -> Tess
step tess bounds =
    case tess.open of
        [] ->
            tess

        -- Pick the first open polygon, check its validity and apply all rules to it
        p :: rest ->
            if not (inside p.centre bounds) || List.any (collides p) tess.closed || hugePoly p bounds then
                { tess | open = rest }

            else
                modify tess p rest


stepN : Tess -> ( Point, Point ) -> Int -> Tess
stepN tess bounds n =
    if List.isEmpty tess.open || n == 0 then
        { tess | closed = List.reverse tess.closed }

    else
        stepN (step tess bounds) bounds (n - 1)


fix : Tess -> ( Point, Point ) -> Tess
fix tess bounds =
    case tess.open of
        [] ->
            { tess | closed = List.reverse tess.closed }

        _ ->
            fix (step tess bounds) bounds


keep0 : Float -> a -> a -> a
keep0 val x y =
    if val == 0 then
        x

    else
        y


placeStart : Tess -> Float -> Float -> Tess
placeStart tess w h =
    let
        centre =
            case tess.rules |> List.head of
                Nothing ->
                    { x = 0, y = 0 }

                Just rule ->
                    rule.anchor.centre

        distance =
            { x = keep0 tess.start.x 0 (tess.start.x * w / tess.size - centre.x)
            , y = keep0 tess.start.y 0 (tess.start.y * h / tess.size - centre.y)
            }
    in
    { tess
        | open = tess.open |> List.map (tr distance)
        , closed = tess.closed |> List.map (tr distance)
    }
