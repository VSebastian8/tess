module RuleBased.Regular exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Shapes exposing (..)
import Tess exposing (Tess, t)
import Util exposing (..)


regularTesselations : List ( String, Tess )
regularTesselations =
    [ ( "Square", squareTess )
    , ( "Rotated Square", rotatedSquareTess )
    , ( "Square Flower", squareFlowerTess )
    , ( "Triangular", triangularTess )
    , ( "Rotated Triangular", rotatedTriangularTess )
    , ( "Hexagonal", hexagonalTess )
    , ( "Hexa Flower", hexagonalFlowerTess )
    ]


squareTess : Tess
squareTess =
    let
        squareRule1 =
            { r
                | anchor = squ
                , additions =
                    [ tr { x = 1, y = 0 } { squ | col = Secondary }
                    , tr { x = 0, y = 1 } { squ | col = Secondary }
                    ]
                , rotatable = False
                , bounds = ( { x = 0, y = 0 }, { x = 3, y = 3 } )
            }

        squareRule2 =
            { r
                | anchor = { squ | col = Secondary }
                , additions =
                    [ tr { x = 1, y = 0 } { squ | col = Ternary }
                    , tr { x = 0, y = 1 } { squ | col = Ternary }
                    ]
                , rotatable = False
                , bounds = ( { x = 0, y = 0 }, { x = 3, y = 3 } )
            }

        squareRule3 =
            { r
                | anchor = { squ | col = Ternary }
                , additions = [ tr { x = 1, y = 0 } squ, tr { x = 0, y = 1 } squ ]
                , rotatable = False
                , bounds = ( { x = 0, y = 0 }, { x = 3, y = 3 } )
            }
    in
    { t
        | rules =
            [ squareRule1
            , squareRule2
            , squareRule3
            ]
        , open = [ squ ]
        , start = { x = 0, y = 0 }
    }


triangularTess : Tess
triangularTess =
    let
        triRule1 =
            { r
                | anchor = eqi
                , additions =
                    [ { eqi | col = Quart } |> rto 60 |> tr (equilateral |> getPoint 2)
                    , tr { x = 1, y = 0 } eqi
                    ]
                , rotatable = False
                , bounds = ( { x = 0, y = 0 }, { x = 2, y = 1 } )
            }

        triRule2 =
            { r
                | anchor = eqi
                , additions =
                    [ { eqi | col = Secondary } |> rto -60 |> tr (equilateral |> getPoint 2) ]
                , rotatable = False
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 2 } )
            }

        triRule3 =
            { r
                | anchor = { eqi | col = Secondary } |> rto -60
                , additions = [ { eqi | col = Ternary } ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 2, y = 1 } )
            }

        triRule4 =
            { r
                | anchor = { eqi | col = Secondary } |> rto -60
                , additions = [ eqi |> tr (equilateral |> setRotation -60 |> getPoint 2) ]
                , rotatable = False
                , bounds = ( { x = -0.5, y = 0 }, { x = 1, y = 2 } )
            }
    in
    { t
        | rules = [ triRule1, triRule2, triRule3, triRule4 ]
        , open = [ eqi |> tr { x = -0.5, y = 0 } ]
        , start = { x = 0, y = 0 }
        , scale = 25
    }


hexagonalTess : Tess
hexagonalTess =
    let
        hexRule1 =
            { r
                | anchor = hex
                , additions = [ { hex | col = Secondary } |> tr (hex.poly |> getPoint 2) ]
                , rotatable = False
                , bounds = ( { x = 0, y = -0.2 }, { x = 3.2, y = 3 } )
            }

        hexRule2 =
            { r
                | anchor = { hex | col = Secondary }
                , additions = [ { hex | col = Ternary } |> tr (hex.poly |> getPoint 2) ]
                , rotatable = False
                , bounds = ( { x = 0, y = -0.2 }, { x = 3.2, y = 3 } )
            }

        hexRule3 =
            { r
                | anchor = { hex | col = Ternary }
                , additions = [ hex |> tr (hex.poly |> getPoint 2) ]
                , rotatable = False
                , bounds = ( { x = 0, y = -0.2 }, { x = 3.2, y = 3 } )
            }

        hexRule4 =
            { r
                | anchor = hex
                , additions = [ { hex | col = Secondary } |> tr (hex.poly |> getPoint 4) |> tr (hex.poly |> getPoint 2 |> neg) ]
                , rotatable = False
                , bounds = ( { x = -1, y = -0.2 }, { x = 3.2, y = 3.2 } )
            }

        hexRule5 =
            { r
                | anchor = { hex | col = Ternary }
                , additions =
                    [ hex |> tr (hex.poly |> getPoint 4) |> tr (hex.poly |> getPoint 2 |> neg) ]
                , rotatable = False
                , bounds = ( { x = -1, y = -0.2 }, { x = 3.2, y = 3.2 } )
            }
    in
    { t
        | rules = [ hexRule1, hexRule2, hexRule3, hexRule4, hexRule5 ]
        , open =
            [ hex |> tr { x = -0.5, y = -0.5 }
            ]
        , start = { x = 0, y = 0 }
        , scale = 40
    }


rotatedSquareTess : Tess
rotatedSquareTess =
    let
        squareRule1 =
            { r
                | anchor = squ
                , additions =
                    [ tr { x = 1, y = 0 } { squ | col = Secondary }
                    , tr { x = 0, y = 1 } { squ | col = Secondary }
                    ]
                , bounds = ( { x = -0.5, y = -0.5 }, { x = 3, y = 3 } )
            }

        squareRule2 =
            { r
                | anchor = { squ | col = Secondary }
                , additions =
                    [ tr { x = 1, y = 0 } { squ | col = Ternary }
                    , tr { x = 0, y = 1 } { squ | col = Ternary }
                    ]
                , bounds = ( { x = -0.5, y = -0.5 }, { x = 3, y = 3 } )
            }

        squareRule3 =
            { r
                | anchor = { squ | col = Ternary }
                , additions = [ tr { x = 1, y = 0 } squ, tr { x = 0, y = 1 } squ ]
                , bounds = ( { x = -0.5, y = -0.5 }, { x = 3, y = 3 } )
            }

        squareRule4 =
            { r
                | anchor = squ |> rto 45
                , additions = [ squ |> rto 45 |> tr (squ.poly |> setRotation 45 |> getPoint 3) |> tr (squ.poly |> setRotation 45 |> getPoint 1 |> neg) ]
                , rotatable = False
                , bounds = ( { x = -0.8, y = -0.8 }, { x = 3, y = 2.8 } )
            }
    in
    { t
        | rules =
            [ squareRule1
            , squareRule2
            , squareRule3
            , squareRule4
            ]
        , open = [ squ |> rto 45 |> tr { x = -1, y = 0 } ]
        , start = { x = 0, y = 0 }
    }


rotatedTriangularTess : Tess
rotatedTriangularTess =
    let
        triRule1 =
            { r
                | anchor = eqi
                , additions =
                    [ { eqi | col = Quart } |> rto 60 |> tr (eqi |> pt 2)
                    , tr { x = 1, y = 0 } eqi
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 2, y = 1 } )
            }

        triRule2 =
            { r
                | anchor = eqi
                , additions =
                    [ { eqi | col = Secondary } |> rto 60 |> tr (eqi |> pt 2 |> mul 2) |> tr { x = -1, y = 0 }
                    , { eqi | col = Secondary } |> rto 60
                    ]
                , bounds = ( { x = 0, y = -1 }, { x = 1, y = 3 } )
            }

        triRule3 =
            { r
                | anchor = { eqi | col = Secondary } |> rto 60
                , additions =
                    [ { eqi | col = Ternary } |> tr (eqi |> rto 60 |> pt 1)
                    , { eqi | col = Ternary } |> tr (eqi |> rto 60 |> pt 1) |> tr { x = -1, y = 0 }
                    ]
                , bounds = ( { x = -0.5, y = 0 }, { x = 2, y = 1 } )
            }

        triRule4 =
            { r
                | anchor = { eqi | col = Secondary } |> rto 60
                , additions = [ eqi, eqi |> tr (eqi |> rto 60 |> pt 1 |> mul 2) |> tr { x = -1, y = 0 } ]
                , bounds = ( { x = 0, y = -2 }, { x = 1, y = 3 } )
            }

        triRule5 =
            { r
                | anchor = eqi
                , additions =
                    [ { eqi | col = Quart } |> rto 60 |> tr (eqi |> pt 2) |> tr { x = -1, y = 0 }
                    , tr { x = -1, y = 0 } eqi
                    ]
                , bounds = ( { x = -1, y = 0 }, { x = 2, y = 1 } )
            }
    in
    { t
        | rules = [ triRule1, triRule2, triRule3, triRule4, triRule5 ]
        , open = [ eqi |> rto 45 ]
        , start = { x = 0.5, y = 0.5 }
        , scale = 25
    }


squareFlowerTess : Tess
squareFlowerTess =
    let
        diag1 =
            { r
                | anchor = squ
                , additions =
                    [ { squ | col = Secondary } |> tr { x = 1, y = 1 } ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 3 } )
            }

        diag2 =
            { r
                | anchor = { squ | col = Secondary }
                , additions =
                    [ { squ | col = Ternary } |> tr { x = 1, y = 1 } ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 3 } )
            }

        diag3 =
            { r
                | anchor = { squ | col = Ternary }
                , additions =
                    [ squ |> tr { x = 1, y = 1 } ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 3 } )
            }

        fill1 =
            { r
                | anchor = squ
                , additions =
                    [ squ |> tr { x = 0, y = -1 } ]
                , bounds = ( { x = -1, y = -2 }, { x = 3, y = 3 } )
            }

        fill2 =
            { r
                | anchor = { squ | col = Secondary }
                , additions =
                    [ { squ | col = Secondary } |> tr { x = 0, y = -1 } ]
                , bounds = ( { x = -1, y = -2 }, { x = 3, y = 3 } )
            }

        fill3 =
            { r
                | anchor = { squ | col = Ternary }
                , additions =
                    [ { squ | col = Ternary } |> tr { x = 0, y = -1 } ]
                , bounds = ( { x = -1, y = -2 }, { x = 3, y = 3 } )
            }
    in
    { t
        | rules =
            [ diag1
            , diag2
            , diag3
            , fill1
            , fill2
            , fill3
            ]
        , open =
            [ { squ | col = Secondary } |> rto -90 |> tr { x = 0, y = 1 }
            , { squ | col = Secondary } |> tr { x = 1, y = 1 }
            , { squ | col = Secondary } |> rto 90 |> tr { x = 1, y = 0 }
            , { squ | col = Secondary } |> rto 180
            ]
        , closed = [ squ ]
    }


hexagonalFlowerTess : Tess
hexagonalFlowerTess =
    let
        diag1 =
            { r
                | anchor = hex
                , additions =
                    [ { hex | col = Secondary } |> tr (hex |> pt 4 |> neg)
                    , { hex | col = Secondary } |> rt hex.centre -60 |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , { hex | col = Secondary } |> rt hex.centre 60 |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -2, y = -2 }, { x = 5, y = 4 } )
            }

        diag2 =
            { r
                | anchor = { hex | col = Secondary }
                , additions =
                    [ { hex | col = Ternary } |> tr (hex |> pt 4 |> neg)
                    , { hex | col = Ternary } |> rt hex.centre -60 |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , { hex | col = Ternary } |> rt hex.centre 60 |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -2, y = -2 }, { x = 5, y = 4 } )
            }

        diag3 =
            { r
                | anchor = { hex | col = Ternary }
                , additions =
                    [ { hex | col = Quart } |> tr (hex |> pt 4 |> neg)
                    , { hex | col = Quart } |> rt hex.centre -60 |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , { hex | col = Quart } |> rt hex.centre 60 |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -2, y = -2 }, { x = 5, y = 4 } )
            }

        diag4 =
            { r
                | anchor = { hex | col = Quart }
                , additions =
                    [ { hex | col = Primary } |> tr (hex |> pt 4 |> neg)
                    , { hex | col = Primary } |> rt hex.centre -60 |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , { hex | col = Primary } |> rt hex.centre 60 |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -2, y = -2 }, { x = 5, y = 4 } )
            }
    in
    { t
        | rules = [ diag1, diag2, diag3, diag4 ]
        , open =
            [ { hex | col = Secondary } |> tr (hex |> pt 4 |> neg)
            , { hex | col = Secondary } |> rt hex.centre -60 |> tr (hex |> pt 1) |> tr (hex |> pt 5 |> neg)
            , { hex | col = Secondary } |> rt hex.centre -120 |> tr (hex |> pt 2)
            , { hex | col = Secondary } |> rt hex.centre 180 |> tr (hex |> pt 4)
            , { hex | col = Secondary } |> rt hex.centre 120 |> tr (hex |> pt 5) |> tr (hex |> pt 1 |> neg)
            , { hex | col = Secondary } |> rt hex.centre 60 |> tr (hex |> pt 2 |> neg)
            ]
                |> List.map (rt hex.centre 30)
        , closed = [ hex |> rt hex.centre 30 ]
        , scale = 40
    }
