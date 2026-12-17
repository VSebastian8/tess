module Shape exposing (..)

import Polygon exposing (..)
import Util exposing (..)


type alias Shape =
    { poly : Polygon, col : Color, centre : Point, dist : Float, scale : Float }


collides : Shape -> Shape -> Bool
collides p1 p2 =
    distance p1.centre p2.centre < p1.dist + p2.dist - epsilon


eq : Shape -> Shape -> Bool
eq p1 p2 =
    equals p1.poly p2.poly && (p1.col == p2.col)


eq2 : Shape -> Shape -> Bool
eq2 p1 p2 =
    (p1.poly.lengths == p2.poly.lengths) && (p1.poly.angles == p2.poly.angles) && (p1.col == p2.col)


tr : Point -> Shape -> Shape
tr p pc =
    { pc | poly = translate p pc.poly, centre = add pc.centre p }


rt : Point -> Float -> Shape -> Shape
rt origin angle pc =
    { pc | poly = pc.poly |> setRotation (angle + pc.poly.rotation) |> setOrigin (rotateAround origin angle pc.poly.origin), centre = pc.centre |> rotateAround origin angle }


rto : Float -> Shape -> Shape
rto =
    rt { x = 0, y = 0 }


sz : Float -> Shape -> Shape
sz size pc =
    let
        p =
            pc.poly
    in
    { pc | poly = { p | lengths = List.map (\l -> l * size) p.lengths }, centre = mul size (sub pc.centre pc.poly.origin) |> add pc.poly.origin, dist = pc.dist * size }


pt : Float -> Shape -> Point
pt alfa pc =
    let
        nextP =
            getPoint (floor alfa) (rescale pc).poly

        prevP =
            getPoint (ceiling alfa) (rescale pc).poly
    in
    add nextP (mul (toFloat (ceiling alfa) - alfa) (sub prevP nextP))


sc : Float -> Shape -> Shape
sc scalar pc =
    let
        p =
            pc.poly
    in
    { pc | poly = { p | origin = mul scalar p.origin }, scale = pc.scale * scalar, centre = mul scalar (sub pc.centre p.origin) |> add (mul scalar p.origin), dist = pc.dist * scalar }


st : Int -> Shape -> Shape
st n pc =
    let
        alfa =
            List.take n pc.poly.angles |> List.foldl (+) 0
    in
    pc |> tr (pc |> pt (toFloat n) |> neg) |> rto -alfa |> rto (180 * toFloat (modBy 2 n))


rescale : Shape -> Shape
rescale pc =
    let
        p =
            pc.poly
    in
    { pc | poly = { p | lengths = List.map (\l -> l * pc.scale) p.lengths } }
