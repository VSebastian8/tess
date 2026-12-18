module RuleBased.Fractal exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Shapes exposing (..)
import Tess exposing (Tess, t)
import Util exposing (..)


fractalTesselations : List ( String, Tess )
fractalTesselations =
    [ ( "Floret Fan", floretFractalTess )
    , ( "Square Diagonal", squareFractalTess )
    , ( "Sierpinski Triangle", sierpinskiTriangleTess )
    , ( "Kuvina Star", kuvinaStarTess )
    , ( "Hexagonal Recursion", hexagonalRecursionTess )
    , ( "Turtle Shell", turtleShellTess )
    , ( "Regular Pentagonal", regularPentagonalTess )
    , ( "Golden Spiral", goldenSpiralTess )
    ]


floretFractalTess : Tess
floretFractalTess =
    let
        slant =
            sub (hexv |> pt 2) (hexv |> pt 1)

        hexa =
            { r
                | anchor = flower
                , additions =
                    [ flower |> tr (hexv |> pt 1) |> tr (hexv |> pt 5 |> neg) |> tr (slant |> mul 1.5)
                    , flower |> tr (hexv |> pt 3.5) |> tr (slant |> mul 0.5)
                    , flower |> tr (hexv |> pt 5 |> mul 1.5) |> tr { x = -1, y = 0 } |> tr (slant |> mul 0.5)
                    , flower |> tr (hexv |> pt 5) |> tr { x = -1, y = 0 } |> tr (slant |> neg |> mul 1.5)
                    , flower |> tr (hexv |> pt 0.5) |> tr (slant |> mul 2.5 |> neg)
                    , flower |> tr (hexv |> pt 4 |> neg) |> tr { x = 1.5, y = 0 }
                    ]
                , bounds = ( { x = -3.3, y = -2.5 }, { x = 7, y = 6.5 } )
            }

        floret =
            { r
                | anchor = flower |> sc 2
                , additions =
                    [ flr |> tr (hexv |> pt 3)
                    , flr |> rto -60 |> tr (hexv |> pt 3)
                    , flr |> rto -120 |> tr (hexv |> pt 3)
                    , flr |> rto 180 |> tr (hexv |> pt 3)
                    , flr |> rto 120 |> tr (hexv |> pt 3)
                    , flr |> rto 60 |> tr (hexv |> pt 3)
                    ]
                , subdivide = True
                , fragment = 0.5
                , bounds = ( { x = -2, y = -1.2 }, { x = 6, y = 6 } )
            }

        fractal =
            { r
                | anchor = flr |> rto -60
                , additions =
                    [ ois |> rto -120 |> tr (flr |> rto -60 |> pt 0.5)
                    , { rgt | col = Secondary } |> sc (1 + 2 * cos (degrees 60)) |> rto 60 |> tr (flr |> rto -60 |> pt 4)
                    , { eqi | col = Ternary } |> rto -180 |> tr (flr |> rto -60 |> pt 1)
                    , { eqi | col = Quart } |> tr (flr |> rto -60 |> pt 4)
                    , { rho | col = Quart } |> tr (flr |> rto -60 |> pt 1) |> tr { x = -1, y = 0 }
                    ]
                , rotatable = True
                , subdivide = True
                , fragment = 0.5
                , bounds = ( { x = -1, y = 0 }, { x = 2, y = 2.5 } )
            }
    in
    { t
        | rules = [ hexa, floret, fractal ]
        , open = [ flower ]
        , scale = 18
    }


squareFractalTess : Tess
squareFractalTess =
    let
        diag =
            { r
                | anchor = squ
                , additions =
                    [ { squ | col = Primary } |> sc (1 / 2)
                    , { squ | col = Primary } |> sc (1 / 2) |> tr { x = 0.5, y = 0.5 }
                    , { squ | col = Secondary } |> sc (1 / 2) |> tr { x = 0.5, y = 0 }
                    , { squ | col = Secondary } |> sc (1 / 2) |> tr { x = 0, y = 0.5 }
                    ]
                , fragment = 1 / 256
                , subdivide = True
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }
    in
    { t
        | rules = [ diag ]
        , open = [ squ ]
        , start = { x = 0.5, y = 0.5 }
        , scale = 0.23
    }


sierpinskiTriangleTess : Tess
sierpinskiTriangleTess =
    let
        rec1 =
            { r
                | anchor = eqi |> rto 60 |> sc 2
                , additions =
                    [ { eqi | col = Primary } |> rto 60 |> tr (eqi |> rto 60 |> pt 1)
                    , { eqi | col = Primary } |> rto 60
                    , { eqi | col = Primary } |> rto 60 |> tr { x = 1, y = 0 }
                    , { eqi | col = Secondary } |> tr (eqi |> rto 60 |> pt 1)
                    ]
                , subdivide = True
                , fragment = 1 / 128
                , bounds = ( { x = 0, y = -1.7 }, { x = 2, y = 2 } )
            }

        rec2 =
            { r
                | anchor = { eqi | col = Secondary } |> sc 2
                , additions =
                    [ { eqi | col = Primary } |> rto 60 |> tr (eqi |> sc 2 |> pt 2.5)
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> tr { x = 1, y = 0 }
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> tr (eqi |> sc 2 |> pt 2.5)
                    ]
                , subdivide = True
                , fragment = 1 / 128
                , bounds = ( { x = 0, y = 0 }, { x = 2, y = 2 } )
            }
    in
    { t | rules = [ rec1, rec2 ], open = [ eqi |> rto 60 ], scale = 0.15 }


hexagonalRecursionTess : Tess
hexagonalRecursionTess =
    let
        recursion =
            { r
                | anchor = { hex | col = Primary } |> sc 2
                , additions =
                    [ { rho | col = Secondary } |> rto -30 |> tr (hex |> pt 1 |> mul 2)
                    , { rho | col = Secondary } |> rto -150 |> tr (hex |> pt 3 |> mul 2)
                    , { rho | col = Secondary } |> rto 90 |> tr (hex |> pt 5 |> mul 2)
                    , { hex | col = Primary } |> rt hex.centre 180
                    , { hex | col = Primary } |> rt hex.centre 180 |> tr (hex |> pt 2)
                    , { hex | col = Primary } |> rt hex.centre 180 |> tr (hex |> pt 4)
                    ]
                , subdivide = True
                , fragment = 1 / 64
                , bounds = ( { x = 0, y = 0 }, { x = 3.4, y = 2 } )
            }
    in
    { t | rules = [ recursion ], open = [ hex ], scale = 0.6 }


turtleShellTess : Tess
turtleShellTess =
    let
        hexTile =
            { r
                | anchor = { hex | col = Ternary }
                , additions =
                    [ { hex | col = Ternary } |> tr (hex |> pt 4 |> neg)
                    , { hex | col = Ternary } |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , { hex | col = Ternary } |> tr (hex |> pt 2)
                    , { hex | col = Ternary } |> tr (hex |> pt 4)
                    , { hex | col = Ternary } |> tr (hex |> pt 1 |> neg) |> tr { x = 0, y = 1 }
                    , { hex | col = Ternary } |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -1.6, y = -2 }, { x = 5, y = 5 } )
            }

        turtle =
            { r
                | anchor = { hex | col = Ternary } |> sc 2
                , additions =
                    [ hex
                    , { hex | col = Secondary } |> tr (hex |> pt 2)
                    , { hex | col = Ternary } |> tr (hex |> pt 4)
                    , { rho | col = Ternary } |> rto -30 |> tr (hex |> pt 1 |> mul 2)
                    , { rho | col = Primary } |> rto -150 |> tr (hex |> pt 3 |> mul 2)
                    , { rho | col = Secondary } |> rto 90 |> tr (hex |> pt 5 |> mul 2)
                    ]
                , subdivide = True
                , bounds = ( { x = 0, y = 0 }, { x = 3.4, y = 2 } )
            }
    in
    { t | rules = [ hexTile, turtle ], open = [ { hex | col = Ternary } ], scale = 18 }


kuvinaStarTess : Tess
kuvinaStarTess =
    let
        triTile1 =
            { r
                | anchor = eqi
                , additions =
                    [ eqi |> rto -60 |> tr (eqi |> pt 1)
                    , eqi |> rto -60
                    , eqi |> tr (eqi |> pt 1)
                    , eqi |> tr (eqi |> pt 1 |> neg)
                    ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 1 } )
            }

        triTile2 =
            { r
                | anchor = eqi
                , additions =
                    [ eqi |> tr (eqi |> pt 2)
                    , eqi |> tr (eqi |> pt 2 |> neg)
                    ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 1 } )
            }

        bigT =
            eqi |> sc (2 * cos (degrees 30))

        subRule =
            { r
                | anchor = bigT
                , additions =
                    [ ois |> rto 150 |> tr bigT.centre
                    , ois |> rto 30 |> tr bigT.centre
                    , ois |> rto -90 |> tr bigT.centre
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 1.7, y = 1 } )
                , subdivide = True
            }

        bigO =
            ois |> rto -30 |> sc 2.7

        hO =
            sin (degrees 30) * 2.7

        hP =
            sin (degrees 30) / (2 * cos (degrees 30))

        rL =
            1 / (2 * cos (degrees 30))

        sca =
            hO / (hP + rL + 1)

        tS =
            2.7 - (2 * cos (degrees 30)) - rL * sca

        tS2 =
            cos (degrees 30) * 2.7 - 1 - tS - sca / 2

        height =
            (bigO |> pt 1).y

        rosc =
            sqrt 2 * 2 * cos (degrees 75)

        prisc =
            height / ((pt 3 pri).y + rosc)

        penta1 =
            { lengths = [ rosc * prisc, prisc, cos (degrees 30) * 2.7 - 1 - rosc * prisc - (pri |> pt 1).x / 2 * prisc, rosc * prisc, 1 - rosc * prisc ]
            , angles = [ 120, 90, 120, 120, 90 ]
            , rotation = 0
            , origin = { x = 0, y = 0 }
            }

        penta2 =
            { lengths = [ 1 - rosc * prisc, rosc * prisc, cos (degrees 30) * 2.7 - 1 - rosc * prisc - (pri |> pt 1).x / 2 * prisc, prisc, rosc * prisc ]
            , angles = [ 120, 120, 90, 120, 90 ]
            , rotation = 0
            , origin = { x = 0, y = 0 }
            }

        pen1 =
            { poly = penta1, col = Primary, centre = { x = tS / 2, y = tS / 2 }, dist = tS2 / 2, scale = 1 }

        pen2 =
            { poly = penta2, col = Primary, centre = { x = tS / 2, y = tS / 2 }, dist = tS2 / 2, scale = 1 }

        back =
            { r
                | anchor = bigO
                , additions = [ { bigO | col = Quart } ]
                , subdivide = True
                , bounds = ( { x = -2.5, y = -0.5 }, { x = 5, y = 2 } )
                , fragment = 0.5
            }

        kuvi =
            { r
                | anchor = bigO
                , additions =
                    [ { pen1 | col = Quart } |> rto -30 |> tr (bigO |> pt 2) |> tr (ois |> rto 180 |> pt 2) |> tr { x = 1, y = 0 }
                    , { pen2 | col = Quart } |> rto -60 |> tr (bigO |> pt 1) |> tr (ois |> rto 120 |> pt 1) |> tr { x = -1, y = 0 }
                    , rho |> rto -90 |> sc (rosc * prisc) |> tr (rho |> rto -90 |> sc (rosc * prisc) |> pt 3 |> neg)
                    , rho |> rto -150 |> sc (rosc * prisc) |> tr { x = 0, y = rosc * prisc }
                    , { pri | col = Ternary } |> sc prisc |> rto 180 |> tr (bigO |> pt 1.5) |> tr { x = (pri |> sc prisc |> pt 1).x / 2, y = 0 }
                    , { eqi | col = Secondary } |> rto -90 |> sc (rosc * prisc) |> tr (rho |> rto -150 |> sc (rosc * prisc) |> pt 1)
                    , { eqi | col = Secondary } |> rto -30 |> sc (rosc * prisc) |> tr (rho |> rto -30 |> sc (rosc * prisc) |> pt 1)
                    , { eqi | col = Secondary } |> rto 60 |> sc (rosc * prisc) |> tr (bigO |> pt 2) |> tr { x = 1, y = 0 }
                    , { eqi | col = Secondary } |> rto 180 |> sc (rosc * prisc) |> tr (bigO |> pt 1) |> tr { x = -1, y = 0 }
                    , { ois | col = Primary } |> rto 120 |> tr (bigO |> pt 1) |> tr { x = -1, y = 0 }
                    , { ois | col = Primary } |> rto 180 |> tr (bigO |> pt 2) |> tr { x = 1, y = 0 }
                    ]
                , subdivide = True
                , bounds = ( { x = -2.5, y = -0.5 }, { x = 5, y = 2 } )
                , fragment = 0.5
            }
    in
    { t
        | rules =
            [ triTile1
            , triTile2
            , subRule
            , kuvi
            , back
            ]
        , open = [ eqi ]
        , scale = 4
    }


regularPentagonalTess : Tess
regularPentagonalTess =
    let
        rows =
            { r
                | anchor = pen
                , additions =
                    [ pen |> tr { x = (pen |> pt 2).x * 2 - 1, y = 0 }
                    , pen |> tr { x = -(pen |> pt 2).x * 2 + 1, y = 0 }
                    ]
                , rotatable = False
                , bounds = ( { x = -2, y = 0 }, { x = 5, y = 2 } )
            }

        shard : Shape
        shard =
            { poly = { lengths = [ 1, 1, 1, 1 ], angles = [ 36, 144, 36, 144 ], rotation = 0, origin = { x = 0, y = 0 } }, centre = { x = 0, y = 0 }, col = Quart, dist = 0, scale = 1 }

        down =
            let
                small =
                    { pen | col = Ternary } |> sc (((pen |> pt 2).x * 2 - 2) / ((pen |> pt 2).x * 2 - 1))
            in
            { r
                | anchor = pen
                , additions =
                    [ shard |> rto 72 |> tr { x = 1, y = 0 }
                    , { pen | col = Secondary } |> rto 180 |> tr (pen |> pt 1)
                    , small |> tr { x = 1, y = 0 } |> tr (small |> pt 4 |> neg)
                    ]
                , rotatable = False
                , bounds = ( { x = -0.5, y = -2 }, { x = 2, y = 4 } )
            }

        up =
            { r
                | anchor = pen
                , additions =
                    [ { pen | col = Secondary } |> rto 180 |> tr (pen |> pt 3) |> tr (pen |> pt 2)
                    ]
                , rotatable = False
                , bounds = ( { x = 0, y = -0.5 }, { x = 2, y = 4 } )
            }

        down2 =
            { r
                | anchor = { pen | col = Secondary } |> rto 180 |> tr (pen |> pt 1)
                , additions =
                    [ pen
                    ]
                , rotatable = False
                , bounds = ( { x = -0.5, y = -2 }, { x = 2, y = 4 } )
            }

        up2 =
            { r
                | anchor = { pen | col = Secondary } |> rto 180 |> tr (pen |> pt 3) |> tr (pen |> pt 2)
                , additions =
                    [ pen
                    ]
                , rotatable = False
                , bounds = ( { x = 0, y = -0.5 }, { x = 2, y = 4 } )
            }

        fractal =
            { r
                | anchor = { pen | col = Ternary }
                , additions =
                    [ { pen | col = Ternary } |> sz 2 |> sc 0.5
                    , { pen | col = Ternary } |> rto 180 |> tr (pen |> pt 3) |> sc (sin (degrees 36)) |> tr (pen |> pt 3)
                    , { pen | col = Ternary } |> rto 180 |> tr { x = 0.5, y = 0 } |> sc 0.45 |> tr { x = 0.5, y = 0 }
                    ]
                , rotatable = True
                , subdivide = True
                , fragment = 0.05
                , bounds = ( { x = -0.5, y = -0.35 }, { x = 2, y = 2.5 } )
            }
    in
    { t
        | rules = [ rows, down, up, down2, up2, fractal ]
        , open = [ pen ]
        , scale = 10
    }


goldenSpiralTess : Tess
goldenSpiralTess =
    let
        grow =
            { r
                | anchor = { squ | col = Secondary }
                , additions =
                    [ squ
                    , { squ | col = Secondary } |> rto 90 |> sc 1.618 |> tr { x = 0, y = 2.618 }
                    ]
                , subdivide = True
                , bounds = ( { x = -1.618 / 2, y = -0.5 }, { x = 1.618 * 2, y = 2 } )
            }
    in
    { t
        | rules = [ grow ]
        , open = [ rect |> rto -90 |> tr { x = 2.618, y = 0 }, { squ | col = Secondary } |> sc 1.618 ]
        , scale = 60
    }
