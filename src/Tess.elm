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
    , start : Point
    , scale : Float
    }


t : Tess
t =
    { rules = []
    , open = []
    , closed = []
    , start = { x = 0.5, y = 0.5 }
    , scale = 30
    }



-- debugTess : Tess -> Bool -> List (Svg msg)
-- debugTess { open, closed, size } _ =
--     (Debug.log "closed: " closed |> List.map rescale |> List.map (\p -> debugPolygonSvg p.poly size { x = 0, y = 0 } p.col 2))
--         ++ (Debug.log "open: " open |> List.map rescale |> List.map (\p -> polygonSvg p.poly size { x = 0, y = 0 } p.col 2))


renderTess : Tess -> Float -> Bool -> List (Svg msg)
renderTess tess size animated =
    if animated then
        renderAnimatedTess tess size

    else
        renderStaticTess tess size


renderStaticTess : Tess -> Float -> List (Svg msg)
renderStaticTess { closed } size =
    closed |> List.map rescale |> List.map (\p -> polygonSvg p.poly size { x = 0, y = 0 } p.col 2)



-- Debug centres
-- ++ (closed
--         |> List.map rescale
--         |> List.map
--             (\p ->
--                 pointSvg (mul size p.centre) 1 { x = 0, y = 0 } 2
--             )
--    )


renderAnimatedTess : Tess -> Float -> List (Svg msg)
renderAnimatedTess { closed } size =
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
hugePoly shape ( b1, b2 ) =
    max b2.x b2.y < shape.scale / 10


onScreen : Shape -> ( Point, Point ) -> Bool
onScreen shape ( b1, b2 ) =
    let
        polygon =
            asPoints (rescale shape).poly

        screen =
            [ b1, b2, { x = b2.x, y = b1.y }, { x = b1.x, y = b2.y } ]

        normal p1 p2 =
            ( p1.y - p2.y, p1.x - p2.x )

        axes =
            ( 1, 0 )
                :: ( 0, 1 )
                :: List.map2 normal polygon (List.drop 1 polygon ++ List.take 1 polygon)

        separates ( ax, ay ) =
            let
                project =
                    List.map (\p -> p.x * ax + p.y * ay)

                a =
                    project polygon

                b =
                    project screen
            in
            Maybe.map2 (<) (List.maximum a) (List.minimum b)
                == Just True
                || Maybe.map2 (<) (List.maximum b) (List.minimum a)
                == Just True
    in
    not (List.isEmpty polygon) && not (List.any separates axes)



-- onScreen p bounds = List.any (\point -> inside point bounds) (asPoints p.poly)
-- inside p.centre ( { x = p1.x - p.dist, y = p1.y - p.dist }, { x = p2.x + p.dist, y = p2.y + p.dist } )


step : Tess -> ( Point, Point ) -> Tess
step tess bounds =
    case tess.open of
        [] ->
            tess

        -- Pick the first open polygon, check its validity and apply all rules to it
        p :: rest ->
            if not (onScreen p bounds) || List.any (collides p) tess.closed || hugePoly p bounds then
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


placeStart : Tess -> Point -> Tess
placeStart tess b =
    let
        centre =
            tess.open
                |> List.foldl (\shp point -> add (rescale shp).centre point) { x = 0, y = 0 }
                |> mul (1 / toFloat (max 1 (List.length tess.open)))

        distance =
            { x = keep0 tess.start.x 0 (tess.start.x * b.x - centre.x)
            , y = keep0 tess.start.y 0 (tess.start.y * b.y - centre.y)
            }
    in
    { tess
        | open = tess.open |> List.map (tr distance)
        , closed = tess.closed |> List.map (tr distance)
    }
