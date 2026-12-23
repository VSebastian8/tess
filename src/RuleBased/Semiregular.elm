module RuleBased.Semiregular exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Shapes exposing (..)
import Tess exposing (Tess, t)
import Util exposing (..)


semiregularTesselations : List ( String, Tess )
semiregularTesselations =
    [ ( "Truncated Square", truncatedSquareTess )
    , ( "Truncated Hexagonal", truncatedHexagonalTess )
    , ( "Trihexagonal", triHexagonalTess )
    , ( "Rhombitrihexagonal", rhombiTriHexagonalTess )
    , ( "Truncated Trihexagonal", truncatedTriHexagonalTess )
    , ( "Snub Trihexagonal", snubTriHexagonalTess )
    , ( "Snub Square", snubSquareTess )
    , ( "Elongated Triangular", elongatedTriangularTess )
    ]


truncatedSquareTess : Tess
truncatedSquareTess =
    let
        rule1 =
            { r
                | anchor = oct
                , additions =
                    [ { squ | col = Ternary } |> rto 45 |> tr { x = 1, y = 0 }
                    , { squ | col = Ternary } |> rto -135
                    , { squ | col = Ternary } |> rto 45 |> tr (oct |> pt 4)
                    , { squ | col = Ternary } |> rto -45 |> tr (oct |> pt 6)
                    ]
                , bounds = ( { x = -1.5, y = -0.5 }, { x = 4, y = 3 } )
            }

        rule2 =
            { r
                | anchor = oct
                , additions =
                    [ { oct | col = Secondary } |> tr (squ |> rto 45 |> pt 2) |> tr { x = 1, y = 0 }
                    , { oct | col = Secondary } |> tr (squ |> rto 45 |> pt 2 |> neg) |> tr { x = -1, y = 0 }
                    ]
                , bounds = ( { x = -2.8, y = 0 }, { x = 6.8, y = 3 } )
            }

        rule3 =
            { r
                | anchor = { oct | col = Secondary }
                , additions =
                    [ oct |> tr (squ |> rto 45 |> pt 2) |> tr { x = 1, y = 0 }
                    , oct |> tr (squ |> rto 45 |> pt 2 |> neg) |> tr { x = -1, y = 0 }
                    ]
                , bounds = ( { x = -2.8, y = 0 }, { x = 6.8, y = 3 } )
            }

        rule4 =
            { r
                | anchor = oct
                , additions =
                    [ { oct | col = Secondary } |> tr (oct |> pt 5)
                    , { oct | col = Secondary } |> tr (oct |> pt 5 |> neg)
                    ]
                , bounds = ( { x = -1, y = -2.2 }, { x = 3, y = 6.8 } )
            }
    in
    { t
        | rules =
            [ rule1
            , rule2
            , rule4
            , rule3
            ]
        , open = [ oct ]
        , scale = 40
    }


truncatedHexagonalTess : Tess
truncatedHexagonalTess =
    let
        rule1 =
            { r
                | anchor = dod
                , additions =
                    [ { eqi | col = Ternary } |> rto 60 |> tr (dod |> pt 1)
                    , { eqi | col = Ternary } |> tr (dod |> pt 3)
                    , { eqi | col = Ternary } |> rto -60 |> tr (dod |> pt 5)
                    , { eqi | col = Ternary } |> rto -120 |> tr (dod |> pt 7)
                    , { eqi | col = Ternary } |> rto 180 |> tr (dod |> pt 9)
                    , { eqi | col = Ternary } |> rto 120 |> tr (dod |> pt 11)
                    ]
                , bounds = ( { x = -1.5, y = -1 }, { x = 5, y = 5 } )
            }

        rule2 =
            { r
                | anchor = { eqi | col = Ternary }
                , additions =
                    [ dod |> st 1 |> rto -90
                    , { dod | col = Secondary } |> rt dod.centre -90 |> tr { x = 1, y = 0 }
                    , { dod | col = Secondary } |> rto 120
                    , { eqi | col = Quart } |> rto 60 |> tr (dod |> pt 1) |> tr { x = 1, y = 0 }
                    ]
                , bounds = ( { x = -3, y = -4 }, { x = 8, y = 7 } )
            }

        rule3 =
            { r
                | anchor = { eqi | col = Quart }
                , additions =
                    [ { dod | col = Secondary } |> tr { x = 1, y = 0 }
                    , { eqi | col = Ternary } |> rto 180 |> tr (dod |> pt 1) |> tr { x = 2, y = 0 }
                    , { eqi | col = Ternary } |> rto 60 |> tr (eqi |> pt 2 |> mul 2) |> tr { x = -1, y = 1 }
                    ]
                , bounds = ( { x = 0, y = -4 }, { x = 4, y = 8 } )
            }
    in
    { t
        | rules = [ rule1, rule2, rule3 ]
        , open = [ dod ]
        , scale = 60
    }


triHexagonalTess : Tess
triHexagonalTess =
    let
        ruleHex1 =
            { r
                | anchor = hexv
                , additions =
                    [ { eqi | col = Secondary } |> rto 60
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> tr (hexv |> pt 1)
                    , { eqi | col = Secondary } |> rto -60 |> tr (hexv |> pt 2)
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rto -120 |> tr (hexv |> pt 3)
                    , { eqi | col = Secondary } |> rto 180 |> tr (hexv |> pt 4)
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rto 120 |> tr (hexv |> pt 5)
                    ]
                , bounds = ( { x = -2, y = -1 }, { x = 5, y = 4 } )
            }

        ruleHex2 =
            { r
                | anchor = { hexv | col = Ternary }
                , additions =
                    [ { eqi | col = Secondary } |> rt eqi.centre -120 |> rto 60
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rt eqi.centre 120 |> tr (hexv |> pt 1)
                    , { eqi | col = Secondary } |> rt eqi.centre -120 |> rto -60 |> tr (hexv |> pt 2)
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rt eqi.centre 120 |> rto -120 |> tr (hexv |> pt 3)
                    , { eqi | col = Secondary } |> rt eqi.centre -120 |> rto 180 |> tr (hexv |> pt 4)
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rt eqi.centre 120 |> rto 120 |> tr (hexv |> pt 5)
                    ]
                , bounds = ( { x = -2, y = -1 }, { x = 5, y = 4 } )
            }

        ruleHex3 =
            { r
                | anchor = { hexv | col = Quart }
                , additions =
                    [ { eqi | col = Secondary } |> rt eqi.centre 120 |> rto 60
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rt eqi.centre -120 |> tr (hexv |> pt 1)
                    , { eqi | col = Secondary } |> rt eqi.centre 120 |> rto -60 |> tr (hexv |> pt 2)
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rt eqi.centre -120 |> rto -120 |> tr (hexv |> pt 3)
                    , { eqi | col = Secondary } |> rt eqi.centre 120 |> rto 180 |> tr (hexv |> pt 4)
                    , { eqi | col = Secondary } |> sz 2 |> sc 0.5 |> rt eqi.centre -120 |> rto 120 |> tr (hexv |> pt 5)
                    ]
                , bounds = ( { x = -2, y = -1 }, { x = 5, y = 4 } )
            }

        ruleTri1 =
            { r
                | anchor = { eqi | col = Secondary } |> rto 60
                , additions =
                    [ hexv
                    , { hexv | col = Quart } |> tr (eqi |> pt 2 |> neg |> mul 2)
                    , { hexv | col = Ternary } |> tr (eqi |> rto 60 |> pt 1 |> mul 2)
                    ]
                , rotatable = True
                , bounds = ( { x = -2, y = -1.5 }, { x = 5, y = 3 } )
            }

        ruleTri2 =
            { r
                | anchor = { eqi | col = Secondary } |> sz 2 |> sc 0.5
                , additions =
                    [ hexv |> tr { x = -1, y = 0 }
                    , { hexv | col = Ternary } |> tr (eqi |> pt 2 |> neg |> mul 2) |> tr { x = 1, y = 0 }
                    , { hexv | col = Quart } |> tr { x = 1, y = 0 }
                    ]
                , rotatable = True
                , bounds = ( { x = -2, y = -1.5 }, { x = 5, y = 3 } )
            }
    in
    { t
        | rules = [ ruleHex1, ruleTri1, ruleHex2, ruleTri2, ruleHex3 ]
        , open = [ hexv ]
    }


rhombiTriHexagonalTess : Tess
rhombiTriHexagonalTess =
    let
        squRule1 =
            { r
                | anchor = { squ | col = Ternary }
                , additions =
                    [ { eqi | col = Secondary } |> rto -30 |> tr { x = 1, y = 0 }
                    , { eqi | col = Secondary } |> rto 30 |> tr (eqi |> rto 30 |> pt 1 |> neg)
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 3 } )
            }

        triRule =
            { r
                | anchor = { eqi | col = Secondary }
                , additions =
                    [ { squ | col = Ternary } |> rto -30 |> tr { x = 1, y = 0 }
                    , { squ | col = Ternary } |> rto 30 |> tr (squ |> rto 30 |> pt 1 |> neg)
                    , { squ | col = Ternary } |> rto 90
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 3 } )
            }

        squRule2 =
            { r
                | anchor = { squ | col = Ternary }
                , additions =
                    [ hexv |> tr (hexv |> pt 4 |> neg)
                    , hexv |> tr { x = 0, y = 1 }
                    ]
                , bounds = ( { x = -1, y = -2 }, { x = 3, y = 5 } )
            }

        hexRule =
            { r
                | anchor = hexv
                , additions =
                    [ { squ | col = Ternary } |> tr { x = 0, y = -1 }
                    , { squ | col = Ternary } |> tr (hexv |> pt 4)
                    , { squ | col = Ternary } |> rto 120 |> tr (hexv |> pt 2)
                    , { squ | col = Ternary } |> rto 60 |> tr (hexv |> pt 3)
                    , { squ | col = Ternary } |> rto -60 |> tr (hexv |> pt 5)
                    , { squ | col = Ternary } |> rto -120
                    ]
                , bounds = ( { x = -1.5, y = -1 }, { x = 4, y = 4 } )
            }
    in
    { t
        | rules = [ squRule1, triRule, squRule2, hexRule ]
        , open = [ { squ | col = Ternary } ]
        , scale = 31
    }


truncatedTriHexagonalTess : Tess
truncatedTriHexagonalTess =
    let
        squRule1 =
            { r
                | anchor = { squ | col = Ternary }
                , additions =
                    [ { hex | col = Secondary } |> tr { x = 1, y = 0 }
                    , { hex | col = Secondary } |> rto 60 |> tr (hex |> pt 2 |> neg) |> tr { x = 0, y = 1 }
                    ]
                , bounds = ( { x = -2, y = -1 }, { x = 5, y = 3 } )
            }

        hexRule =
            { r
                | anchor = { hex | col = Secondary }
                , additions =
                    [ { squ | col = Ternary } |> rto -60 |> tr (hex |> pt 3)
                    , { squ | col = Ternary } |> tr { x = -1, y = 0 }
                    , { squ | col = Ternary } |> rto 60 |> tr (hex |> pt 1)
                    ]
                , bounds = ( { x = -2, y = 0 }, { x = 5, y = 3 } )
            }

        squRule2 =
            { r
                | anchor = { squ | col = Ternary }
                , additions =
                    [ dod |> tr ((dod |> pt 8) |> neg)
                    , dod |> tr { x = 0, y = 1 } |> tr (dod |> pt 1 |> neg)
                    ]
                , bounds = ( { x = -2, y = -4 }, { x = 5, y = 9 } )
            }
    in
    { t
        | rules =
            [ squRule1
            , hexRule
            , squRule2
            ]
        , open = [ { squ | col = Ternary } ]
        , scale = 56
    }


snubTriHexagonalTess : Tess
snubTriHexagonalTess =
    let
        hexRule1 =
            { r
                | anchor = hexv
                , additions =
                    [ { eqi | col = Secondary } |> rto 60
                    , { eqi | col = Ternary } |> rto 120 |> tr (hexv |> pt 1)
                    , { eqi | col = Secondary } |> rto 60 |> tr (hexv |> pt 1)
                    , { eqi | col = Ternary } |> tr (eqi |> pt 1)
                    , { eqi | col = Secondary } |> rto 60 |> tr (hexv |> pt 2)
                    , { eqi | col = Ternary } |> tr (hexv |> pt 2)
                    , { eqi | col = Secondary } |> rto 60 |> tr (hexv |> pt 3)
                    , { eqi | col = Ternary } |> tr (hexv |> pt 3)
                    , { eqi | col = Secondary } |> rto -60 |> tr (hexv |> pt 3)
                    , { eqi | col = Ternary } |> tr (hexv |> pt 4)
                    , { eqi | col = Secondary } |> rto -60 |> tr (hexv |> pt 4)
                    , { eqi | col = Ternary } |> rto -120 |> tr (hexv |> pt 4)
                    , { eqi | col = Secondary } |> rto -60 |> tr (hexv |> pt 5)
                    , { eqi | col = Ternary } |> rto -120 |> tr (hexv |> pt 5)
                    , { eqi | col = Secondary } |> rto -180 |> tr (hexv |> pt 5)
                    , { eqi | col = Ternary } |> rto -120
                    , { eqi | col = Secondary } |> rto -180
                    , { eqi | col = Ternary } |> rto 120
                    ]
                , bounds = ( { x = -2, y = -2 }, { x = 5, y = 5 } )
            }

        diag =
            hexv |> pt 5 |> neg

        hexRule2 =
            { r
                | anchor = hexv
                , additions =
                    [ hexv |> tr diag |> tr (hexv |> pt 4 |> neg)
                    , hexv |> tr diag |> tr { x = 2, y = 0 }
                    , hexv |> tr (hexv |> pt 3) |> tr { x = 1, y = 0 }
                    , hexv |> tr (diag |> neg) |> tr (hexv |> pt 4)
                    , hexv |> tr (diag |> neg) |> tr { x = -2, y = 0 }
                    , hexv |> tr (hexv |> pt 3 |> neg) |> tr { x = -1, y = 0 }
                    ]
                , bounds = ( { x = -3, y = -3 }, { x = 7, y = 7 } )
            }
    in
    { t
        | rules = [ hexRule1, hexRule2 ]
        , open = [ hexv ]
    }


snubSquareTess : Tess
snubSquareTess =
    let
        triRight =
            { r
                | anchor = eqi |> rto -30
                , additions =
                    [ { squ | col = Ternary } |> rto 60
                    , { squ | col = Ternary } |> rto 30 |> tr { x = 0, y = 1 }
                    , { eqi | col = Secondary } |> rto 60 |> tr (eqi |> rto -30 |> pt 1)
                    , { eqi | col = Secondary } |> rto -120 |> tr (eqi |> rto -30 |> pt 1) |> tr { x = 1, y = 0 }
                    ]
                , bounds = ( { x = 0, y = -1 }, { x = 2, y = 3 } )
            }

        triUp =
            { r
                | anchor = { eqi | col = Secondary } |> rto 60
                , additions =
                    [ eqi |> rto -30 |> tr (eqi |> rto 60 |> pt 1) |> tr { x = 0, y = -1 }
                    , eqi |> rto 150 |> tr (eqi |> rto 60 |> pt 1)
                    ]
                , bounds = ( { x = 0, y = -2 }, { x = 1, y = 2 } )
            }

        triDown =
            { r
                | anchor = { eqi | col = Secondary } |> rto 60
                , additions =
                    [ eqi |> rto -30 |> tr (eqi |> rto 30 |> pt 2 |> neg)
                    , eqi |> rto 150 |> tr (eqi |> rto 150 |> pt 1 |> neg) |> tr { x = 1, y = 0 }
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 1.5 } )
            }

        triDown2 =
            { r
                | anchor = { eqi | col = Primary } |> rto 60
                , additions =
                    [ { eqi | col = Secondary } |> rto -30 |> tr (eqi |> rto 30 |> pt 2 |> neg)
                    , { eqi | col = Secondary } |> rto 150 |> tr (eqi |> rto 150 |> pt 1 |> neg) |> tr { x = 1, y = 0 }
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 1.5 } )
            }
    in
    { t
        | rules = [ triRight, triUp, triDown, triDown2 ]
        , open =
            [ eqi |> rto -30 |> tr { x = (eqi |> rto -30).centre.x, y = 0 }
            , eqi |> rto 150 |> tr { x = (eqi |> rto -30).centre.x, y = 0 } |> tr { x = 0, y = 1 }
            ]
        , scale = 25
    }


elongatedTriangularTess : Tess
elongatedTriangularTess =
    let
        squareRule1 =
            { r
                | anchor = squ
                , additions =
                    [ tr { x = 1, y = 0 } { squ | col = Quart }
                    , tr { x = -1, y = 0 } { squ | col = Quart }
                    ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 1 } )
            }

        squareRule2 =
            { r
                | anchor = squ
                , additions =
                    [ { eqi | col = Secondary } |> rto -60 |> tr { x = 0, y = 1 }
                    , { eqi | col = Ternary } |> tr { x = 0, y = 1 }
                    , { eqi | col = Secondary } |> rto -60 |> tr { x = 1, y = 1 }
                    ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 1 } )
            }

        squareRule3 =
            { r
                | anchor = { squ | col = Quart }
                , additions =
                    [ { eqi | col = Secondary } |> rto -60 |> tr { x = 0, y = 1 }
                    , { eqi | col = Ternary } |> tr { x = 0, y = 1 }
                    , { eqi | col = Secondary } |> rto -60 |> tr { x = 1, y = 1 }
                    ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 1 } )
            }

        squareRule4 =
            { r
                | anchor = squ
                , additions =
                    [ squ |> tr { x = 0, y = 1 } |> tr (eqi |> rto -60 |> pt 2) ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 3 } )
            }

        squareRule5 =
            { r
                | anchor = { squ | col = Quart }
                , additions =
                    [ tr { x = 1, y = 0 } squ
                    , tr { x = -1, y = 0 } squ
                    ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 1 } )
            }
    in
    { t
        | rules = [ squareRule1, squareRule5, squareRule2, squareRule3, squareRule4 ]
        , open = [ squ ]
        , start = { x = 0.5, y = 0 }
        , scale = 25
    }
