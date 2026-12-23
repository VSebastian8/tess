module Shapes exposing (..)

import Polygon exposing (..)
import Shape exposing (..)
import Util exposing (..)



-- Regular


equilateral : Polygon
equilateral =
    { lengths = [ 1, 1, 1 ]
    , angles = [ 60, 60, 60 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


eqi : Shape
eqi =
    { poly = equilateral, col = Primary, centre = { x = 0.5, y = sqrt 3 / 6 }, dist = sqrt 3 / 6, scale = 1 }


square : Polygon
square =
    { lengths = [ 1, 1, 1, 1 ]
    , angles = [ 90, 90, 90, 90 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


squ : Shape
squ =
    { poly = square, col = Primary, centre = { x = 0.5, y = 0.5 }, dist = 0.5, scale = 1 }


pentagon : Polygon
pentagon =
    { lengths = [ 1, 1, 1, 1, 1 ]
    , angles = [ 108, 108, 108, 108, 108 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


pen : Shape
pen =
    { poly = pentagon, col = Primary, centre = { x = 0.5, y = 0.5 * tan (degrees 54) }, dist = 0.5 * tan (degrees 54), scale = 1 }


hexagon : Polygon
hexagon =
    { lengths = [ 1, 1, 1, 1, 1, 1 ]
    , angles = [ 120, 120, 120, 120, 120, 120 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


hex : Shape
hex =
    hexv |> rto 30


hexv : Shape
hexv =
    { poly = hexagon, col = Primary, centre = { x = 0.5, y = (hexagon |> getPoint 2).y }, dist = 0.86, scale = 1 }


octagon : Polygon
octagon =
    { lengths = [ 1, 1, 1, 1, 1, 1, 1, 1 ]
    , angles = [ 135, 135, 135, 135, 135, 135, 135, 135 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


oct : Shape
oct =
    { poly = octagon, col = Primary, centre = { x = 0.5, y = 0.5 + sqrt 0.5 }, dist = 0.5 + sqrt 0.5, scale = 1 }


dodecagon : Polygon
dodecagon =
    { lengths = [ 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1 ]
    , angles = [ 150, 150, 150, 150, 150, 150, 150, 150, 150, 150, 150, 150 ]
    , rotation = 30
    , origin = { x = 0, y = 0 }
    }


dod : Shape
dod =
    { poly = dodecagon, col = Primary, centre = { x = 0.5 + sqrt 3 / 2, y = 0.5 + sqrt 3 / 2 }, dist = 1 + sqrt 3 / 2, scale = 1 }



-- Triangles


isosceles : Polygon
isosceles =
    { lengths = [ 1, 2 * cos (degrees 45), 1 ]
    , angles = [ 45, 45, 90 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


iso : Shape
iso =
    { poly = isosceles, col = Primary, centre = { x = 1 / 3, y = 1 / 3 }, dist = 1 / 6, scale = 1 }


obtuseIso : Polygon
obtuseIso =
    { lengths = [ 1, 2 * cos (degrees 30), 1 ]
    , angles = [ 30, 30, 120 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


ois : Shape
ois =
    { poly = obtuseIso, col = Primary, centre = mul (2 / 3) { x = 0.25, y = cos (degrees 30) / 2 }, dist = mag { x = 0.25, y = cos (degrees 30) / 2 } / 3, scale = 1 }


right : Polygon
right =
    { lengths = [ 1, cos (degrees 30), cos (degrees 60) ]
    , angles = [ 30, 90, 60 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


rgt : Shape
rgt =
    let
        c =
            add (right |> getPoint 1) (sub (right |> getPoint 2) (right |> getPoint 1) |> mul 0.5) |> mul (2 / 3)
    in
    { poly = right, col = Primary, centre = c, dist = 0.12, scale = 1 }


left : Polygon
left =
    { lengths = [ 1, cos (degrees 60), cos (degrees 30) ]
    , angles = [ 60, 90, 30 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


lft : Shape
lft =
    let
        c =
            add (left |> getPoint 1) (sub (left |> getPoint 2) (left |> getPoint 1) |> mul 0.5) |> mul (2 / 3)
    in
    { poly = left, col = Primary, centre = c, dist = 0.12, scale = 1 }


halfKite : Polygon
halfKite =
    { lengths = [ 1, 0.618, 1 ]
    , angles = [ 72, 72, 36 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


hkit : Shape
hkit =
    { poly = halfKite, col = Primary, centre = centroid { x = 0, y = 0 } (getPoint 1 halfKite) (getPoint 2 halfKite), dist = 0.12, scale = 1 }


halfDart : Polygon
halfDart =
    { lengths = [ 1, 0.618, 0.618 ]
    , angles = [ 36, 108, 36 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


hdrt : Shape
hdrt =
    { poly = halfDart, col = Primary, centre = centroid { x = 0, y = 0 } (getPoint 1 halfDart) (getPoint 2 halfDart), dist = 0.12, scale = 1 }



-- Quads


rhombus : Polygon
rhombus =
    { lengths = [ 1, 1, 1, 1 ]
    , angles = [ 60, 120, 60, 120 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


rho : Shape
rho =
    { poly = rhombus, col = Primary, centre = { x = cos (degrees 60) / 2, y = cos (degrees 30) / 2 }, dist = cos (degrees 30) * cos (degrees 30) / 2, scale = 1 }


kite : Polygon
kite =
    { lengths = [ cos (degrees 30), cos (degrees 60), cos (degrees 60), cos (degrees 30) ]
    , angles = [ 90, 120, 90, 60 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


kit : Shape
kit =
    let
        c =
            add (sub (kite |> getPoint 3) (kite |> getPoint 1) |> mul 0.5) (kite |> getPoint 1)
    in
    { poly = kite, col = Primary, centre = c, dist = 0.21, scale = 1 }


rectangle : Polygon
rectangle =
    { lengths = [ 1.618, 1, 1.618, 1 ]
    , angles = [ 90, 90, 90, 90 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


rect : Shape
rect =
    { poly = rectangle, col = Primary, centre = { x = 1.618 / 2, y = 0.5 }, dist = 0.5, scale = 1 }



-- Pentagons


floret : Polygon
floret =
    { lengths = [ 1 + 2 * cos (degrees 60), 1, 1, 1, 1 + 2 * cos (degrees 60) ]
    , angles = [ 120, 120, 120, 120, 60 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


flr : Shape
flr =
    { poly = floret, col = Primary, centre = { x = 1 + cos (degrees 60), y = sin (degrees 60) * (1 + 2 * cos (degrees 60)) / 2 }, dist = 0.5, scale = 1 }


cairo : Polygon
cairo =
    { lengths = [ sqrt 2 * 2 * cos (degrees 75), 1, 1, 1, 1 ]
    , angles = [ 120, 90, 120, 90, 120 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


car : Shape
car =
    { poly = cairo, col = Primary, centre = { x = sqrt 2 * cos (degrees 75), y = (cos (degrees 30) + sin (degrees 30)) / 2 }, dist = 0.5, scale = 1 }


prism : Polygon
prism =
    { lengths = [ 2 * cos (degrees 30) * sqrt 2 * 2 * cos (degrees 75), 1, sqrt 2 * 2 * cos (degrees 75), sqrt 2 * 2 * cos (degrees 75), 1 ]
    , angles = [ 90, 120, 120, 120, 90 ]
    , rotation = 0
    , origin = { x = 0, y = 0 }
    }


pri : Shape
pri =
    { poly = prism, col = Primary, centre = { x = cos (degrees 30) * sqrt 2 * 2 * cos (degrees 75), y = 0.5 }, dist = 0.5, scale = 1 }


flower : Shape
flower =
    { poly = { lengths = List.repeat 18 1, angles = List.concat (List.repeat 6 [ 120, 120, -120 ]), rotation = 60, origin = { x = 0, y = 0 } }, col = Primary, dist = hexv.dist + 0.1, centre = hexv.centre, scale = 0.5 }


{-| (x, y, z) need to form a correct triangle:

Given x, y we have: sqrt(x ^ 2 + y ^ 2 - 1/2) < z < sqrt(x ^ 2 + y ^ 2 + 1/2)

-}
convexHexa : Polygon
convexHexa =
    let
        ( x, y, z ) =
            ( 2.2, 2.5, 1 )

        ( a, b, c ) =
            ( x, y, z ) |> tripleOp (\w -> 2 * w * cos (degrees 30))

        ( a_ang, b_ang, c_ang ) =
            zip3
                (( a ^ 2, b ^ 2, c ^ 2 ) |> tripleOp (\s -> a ^ 2 + b ^ 2 + c ^ 2 - 2 * s))
                (( a, b, c ) |> tripleOp (\w -> 2 * a * b * c / w))
                |> tripleOp (\( s, w ) -> s / w)

        ( a_angle, b_angle, c_angle ) =
            ( c_ang, a_ang, b_ang )
                |> tripleOp acos
                |> tripleOp (\w -> w * 57.29578)
                |> tripleOp (\w -> w + 60)
    in
    { lengths = [ x, y, y, z, z, x ]
    , angles = [ a_angle, 120, b_angle, 120, c_angle, 120 ]
    , rotation = 20
    , origin = { x = 0, y = 0 }
    }
