module RuleBased.Laves exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Shapes exposing (..)
import Tess exposing (Tess, t)
import Util exposing (..)


lavesTesselations : List ( String, Tess )
lavesTesselations =
    [ ( "Triakis Triangular", triakisTriangularTess )
    , ( "Triakis Star", triakisStarTess )
    , ( "Rhombile", rhombileTess )
    , ( "Rhombile Star", rhombileStarTess )
    , ( "Tetrakis Square", tetrakisSquareTess )
    , ( "Disdyakis Rhombile", disdyakisRhombileTess )
    , ( "Deltoidal Trihexagonal", deltodailTriHexagonalTess )
    , ( "Cairo Pentagonal", cairoPentagonalTess )
    , ( "Floret Pentagonal", floretPentagonalTess )
    , ( "Prismatic Pentagonal", prismaticPentagonalTess )
    ]


triakisTriangularTess : Tess
triakisTriangularTess =
    let
        triTile1 =
            { r
                | anchor = eqi
                , additions =
                    [ { eqi | col = Secondary } |> rto -60 |> tr (eqi |> pt 1)
                    , { eqi | col = Secondary } |> rto -60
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

        subRule1 =
            { r
                | anchor = bigT
                , additions =
                    [ ois |> rto 150 |> tr bigT.centre
                    , { ois | col = Secondary } |> rto 30 |> tr bigT.centre
                    , { ois | col = Ternary } |> rto -90 |> tr bigT.centre
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 1.7, y = 1 } )
                , subdivide = True
                , rotatable = False
            }

        subRule2 =
            { r
                | anchor = { bigT | col = Secondary } |> rto -60
                , additions =
                    [ ois |> rto 90 |> tr (bigT |> rto -60).centre
                    , { ois | col = Secondary } |> rto -30 |> tr (bigT |> rto -60).centre
                    , { ois | col = Ternary } |> rto -150 |> tr (bigT |> rto -60).centre
                    ]
                , bounds = ( { x = -(cos (degrees 30)), y = 0 }, { x = 1.7, y = 1 } )
                , subdivide = True
                , rotatable = False
            }
    in
    { t
        | rules =
            [ triTile1
            , triTile2
            , subRule1
            , subRule2
            ]
        , open = [ eqi ]
        , scale = 15
    }


rhombileTess : Tess
rhombileTess =
    let
        hexTile =
            { r
                | anchor = hex
                , additions =
                    [ hex |> tr (hex |> pt 4 |> neg)
                    , hex |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , hex |> tr (hex |> pt 2)
                    , hex |> tr (hex |> pt 4)
                    , hex |> tr (hex |> pt 1 |> neg) |> tr { x = 0, y = 1 }
                    , hex |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -1.6, y = -2 }, { x = 5, y = 5 } )
            }

        subRule1 =
            { r
                | anchor = hex
                , additions =
                    [ rho |> rto 90 |> tr (hex |> pt 5)
                    , { rho | col = Ternary } |> rto -30 |> tr (hex |> pt 1)
                    , { rho | col = Secondary } |> rto 210 |> tr (hex |> pt 3)
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 1.7, y = 1 } )
                , subdivide = True
                , rotatable = False
            }
    in
    { t
        | rules =
            [ hexTile
            , subRule1
            ]
        , open = [ hex ]
    }


tetrakisSquareTess : Tess
tetrakisSquareTess =
    let
        sqTile =
            { r
                | anchor = squ
                , additions =
                    [ squ |> tr { x = 0, y = -1 }
                    , squ |> tr { x = 1, y = -1 }
                    , squ |> tr { x = 1, y = 0 }
                    , squ |> tr { x = 1, y = 1 }
                    , squ |> tr { x = 0, y = 1 }
                    , squ |> tr { x = -1, y = 1 }
                    , squ |> tr { x = -1, y = 0 }
                    , squ |> tr { x = -1, y = -1 }
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 3 } )
            }

        subRule1 =
            { r
                | anchor = squ |> sc (sqrt 2)
                , additions =
                    [ iso |> rto -135 |> tr (squ |> sc (sqrt 2)).centre
                    , { iso | col = Ternary } |> rto 135 |> tr (squ |> sc (sqrt 2)).centre
                    , { iso | col = Secondary } |> rto 45 |> tr (squ |> sc (sqrt 2)).centre
                    , { iso | col = Quart } |> rto -45 |> tr (squ |> sc (sqrt 2)).centre
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = sqrt 2, y = sqrt 2 } )
                , subdivide = True
                , rotatable = False
            }
    in
    { t
        | rules = [ sqTile, subRule1 ]
        , open = [ squ ]
        , scale = 20
    }


disdyakisRhombileTess : Tess
disdyakisRhombileTess =
    let
        hexTile =
            { r
                | anchor = hex
                , additions =
                    [ hex |> tr (hex |> pt 4 |> neg)
                    , hex |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , hex |> tr (hex |> pt 2)
                    , hex |> tr (hex |> pt 4)
                    , hex |> tr (hex |> pt 1 |> neg) |> tr { x = 0, y = 1 }
                    , hex |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -1.6, y = -2 }, { x = 5, y = 5 } )
            }

        subRule1 =
            { r
                | anchor = hex
                , additions =
                    [ rgt |> rto -30
                    , { lft | col = Secondary } |> rto 150 |> tr hex.centre
                    , { rgt | col = Ternary } |> rto -90 |> tr (hex |> pt 1)
                    , lft |> rto 90 |> tr hex.centre
                    , { rgt | col = Secondary } |> rto -150 |> tr (hex |> pt 2)
                    , { lft | col = Ternary } |> rto 30 |> tr hex.centre
                    , rgt |> rto 150 |> tr (hex |> pt 3)
                    , { lft | col = Secondary } |> rto -30 |> tr hex.centre
                    , { rgt | col = Ternary } |> rto 90 |> tr (hex |> pt 4)
                    , lft |> rto -90 |> tr hex.centre
                    , { rgt | col = Secondary } |> rto 30 |> tr (hex |> pt 5)
                    , { lft | col = Ternary } |> rto -150 |> tr hex.centre
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 1.7, y = 1 } )
                , subdivide = True
                , rotatable = False
            }
    in
    { t
        | rules = [ hexTile, subRule1 ]
        , open = [ hex ]
        , scale = 20
    }


deltodailTriHexagonalTess : Tess
deltodailTriHexagonalTess =
    let
        triTile1 =
            { r
                | anchor = eqi
                , additions =
                    [ { eqi | col = Secondary } |> rto -60 |> tr (eqi |> pt 1)
                    , { eqi | col = Secondary } |> rto -60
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
                    [ eqi |> tr (eqi |> pt 2) |> tr { x = -1, y = 0 }
                    , eqi |> tr (eqi |> pt 2 |> neg) |> tr { x = 1, y = 0 }
                    ]
                , rotatable = False
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 1 } )
            }

        bigT =
            eqi |> sc (2 * cos (degrees 30))

        subRule1 =
            { r
                | anchor = bigT
                , additions =
                    [ { kit | col = Secondary }
                    , { kit | col = Ternary } |> rto -120 |> tr (bigT |> pt 1)
                    , kit |> rto 120 |> tr (bigT |> pt 2)
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 1.7, y = 1 } )
                , subdivide = True
                , rotatable = False
            }

        subRule2 =
            { r
                | anchor = { bigT | col = Secondary } |> rto -60
                , additions =
                    [ kit |> rto -60
                    , { kit | col = Secondary } |> rto -180 |> tr (bigT |> rto -60 |> pt 1)
                    , { kit | col = Ternary } |> rto 60 |> tr (bigT |> rto -60 |> pt 2)
                    ]
                , bounds = ( { x = -(cos (degrees 30)), y = 0 }, { x = 1.7, y = 1 } )
                , subdivide = True
                , rotatable = False
            }
    in
    { t
        | rules =
            [ triTile1
            , triTile2
            , subRule1
            , subRule2
            ]
        , open = [ eqi ]
        , scale = 15
    }


cairoPentagonalTess : Tess
cairoPentagonalTess =
    let
        rhomb1 =
            { r
                | anchor = car |> rto 90
                , additions =
                    [ { car | col = Quart } |> tr (car |> rto 90 |> pt 3)
                    , { car | col = Ternary } |> rto 180 |> tr (car |> rto 90 |> pt 3) |> tr (car |> pt 1)
                    , { car | col = Secondary } |> rto -90 |> tr (car |> rto 90 |> pt 2) |> tr (car |> rto 90 |> pt 4) |> tr (sub (car |> pt 2) (car |> pt 4))
                    ]
                , bounds = ( { x = 0, y = -1.8 }, { x = 3.5, y = 3 } )
            }

        rhomb2 =
            { r
                | anchor = { car | col = Secondary } |> rto 90
                , additions =
                    [ { car | col = Ternary } |> tr (car |> rto 90 |> pt 3)
                    , { car | col = Quart } |> rto 180 |> tr (car |> rto 90 |> pt 3) |> tr (car |> pt 1)
                    , car |> rto -90 |> tr (car |> rto 90 |> pt 2) |> tr (car |> rto 90 |> pt 4) |> tr (sub (car |> pt 2) (car |> pt 4))
                    ]
                , bounds = ( { x = 0, y = -1.8 }, { x = 3.5, y = 3 } )
            }

        leftR =
            { r
                | anchor = car |> rto 90
                , additions =
                    [ { car | col = Secondary } |> rto 270 |> tr (car |> rto 90 |> pt 1)
                    , { car | col = Ternary } |> rto -30 |> st 3
                    , { car | col = Quart } |> rto 150 |> st 3 |> tr { x = 0, y = -(car |> pt 1).x }
                    ]
                , bounds = ( { x = -1.5, y = -2 }, { x = 3, y = 3.5 } )
            }

        rightR =
            { r
                | anchor = { car | col = Secondary } |> rto 90
                , additions = [ car |> rto 270 |> tr (car |> rto 90 |> pt 1) ]
                , bounds = ( { x = -1.25, y = -0.8 }, { x = 2.5, y = 1 } )
            }

        upR =
            { r
                | anchor = { car | col = Ternary } |> rto 180
                , additions = [ car |> rto 90 |> tr (car |> rto 180 |> pt 3) ]
                , bounds = ( { x = -1, y = -2.5 }, { x = 2, y = 2.5 } )
            }

        downR =
            { r
                | anchor = { car | col = Quart } |> rto 180
                , additions = [ { car | col = Secondary } |> rto 90 |> tr (car |> rto 180 |> pt 3) ]
                , bounds = ( { x = -1, y = -2.5 }, { x = 2, y = 2.5 } )
            }
    in
    { t
        | rules = [ rhomb1, rhomb2, leftR, rightR, upR, downR ]
        , open = [ car |> rto 90 |> tr { x = -1, y = 0 } ]
        , scale = 45
    }


floretPentagonalTess : Tess
floretPentagonalTess =
    let
        slant =
            sub (hexv |> pt 2) (hexv |> pt 1)

        star1 =
            { r
                | anchor = flower
                , additions =
                    [ { flower | col = Secondary } |> tr (hexv |> pt 1) |> tr (hexv |> pt 5 |> neg) |> tr (slant |> mul 1.5)
                    , { flower | col = Ternary } |> tr (hexv |> pt 3.5) |> tr (slant |> mul 0.5)
                    , { flower | col = Secondary } |> tr (hexv |> pt 5 |> mul 1.5) |> tr { x = -1, y = 0 } |> tr (slant |> mul 0.5)
                    , { flower | col = Ternary } |> tr (hexv |> pt 5) |> tr { x = -1, y = 0 } |> tr (slant |> neg |> mul 1.5)
                    , { flower | col = Secondary } |> tr (hexv |> pt 0.5) |> tr (slant |> mul 2.5 |> neg)
                    , { flower | col = Ternary } |> tr (hexv |> pt 4 |> neg) |> tr { x = 1.5, y = 0 }
                    ]
                , bounds = ( { x = -3.3, y = -2.5 }, { x = 7, y = 6.5 } )
            }

        star2 =
            { r
                | anchor = { flower | col = Secondary }
                , additions =
                    [ { flower | col = Ternary } |> tr (hexv |> pt 1) |> tr (hexv |> pt 5 |> neg) |> tr (slant |> mul 1.5)
                    , { flower | col = Primary } |> tr (hexv |> pt 3.5) |> tr (slant |> mul 0.5)
                    , { flower | col = Ternary } |> tr (hexv |> pt 5 |> mul 1.5) |> tr { x = -1, y = 0 } |> tr (slant |> mul 0.5)
                    , { flower | col = Primary } |> tr (hexv |> pt 5) |> tr { x = -1, y = 0 } |> tr (slant |> neg |> mul 1.5)
                    , { flower | col = Ternary } |> tr (hexv |> pt 0.5) |> tr (slant |> mul 2.5 |> neg)
                    , { flower | col = Primary } |> tr (hexv |> pt 4 |> neg) |> tr { x = 1.5, y = 0 }
                    ]
                , bounds = ( { x = -3.3, y = -2.5 }, { x = 7, y = 6.5 } )
            }

        star3 =
            { r
                | anchor = { flower | col = Ternary }
                , additions =
                    [ { flower | col = Primary } |> tr (hexv |> pt 1) |> tr (hexv |> pt 5 |> neg) |> tr (slant |> mul 1.5)
                    , { flower | col = Secondary } |> tr (hexv |> pt 3.5) |> tr (slant |> mul 0.5)
                    , { flower | col = Primary } |> tr (hexv |> pt 5 |> mul 1.5) |> tr { x = -1, y = 0 } |> tr (slant |> mul 0.5)
                    , { flower | col = Secondary } |> tr (hexv |> pt 5) |> tr { x = -1, y = 0 } |> tr (slant |> neg |> mul 1.5)
                    , { flower | col = Primary } |> tr (hexv |> pt 0.5) |> tr (slant |> mul 2.5 |> neg)
                    , { flower | col = Secondary } |> tr (hexv |> pt 4 |> neg) |> tr { x = 1.5, y = 0 }
                    ]
                , bounds = ( { x = -3.3, y = -2.5 }, { x = 7, y = 6.5 } )
            }

        sub1 =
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

        sub2 =
            { r
                | anchor = { flower | col = Secondary } |> sc 2
                , additions =
                    [ { flr | col = Secondary } |> tr (hexv |> pt 3)
                    , { flr | col = Secondary } |> rto -60 |> tr (hexv |> pt 3)
                    , { flr | col = Secondary } |> rto -120 |> tr (hexv |> pt 3)
                    , { flr | col = Secondary } |> rto 180 |> tr (hexv |> pt 3)
                    , { flr | col = Secondary } |> rto 120 |> tr (hexv |> pt 3)
                    , { flr | col = Secondary } |> rto 60 |> tr (hexv |> pt 3)
                    ]
                , subdivide = True
                , fragment = 0.5
                , bounds = ( { x = -2, y = -1.2 }, { x = 6, y = 6 } )
            }

        sub3 =
            { r
                | anchor = { flower | col = Ternary } |> sc 2
                , additions =
                    [ { flr | col = Ternary } |> tr (hexv |> pt 3)
                    , { flr | col = Ternary } |> rto -60 |> tr (hexv |> pt 3)
                    , { flr | col = Ternary } |> rto -120 |> tr (hexv |> pt 3)
                    , { flr | col = Ternary } |> rto 180 |> tr (hexv |> pt 3)
                    , { flr | col = Ternary } |> rto 120 |> tr (hexv |> pt 3)
                    , { flr | col = Ternary } |> rto 60 |> tr (hexv |> pt 3)
                    ]
                , subdivide = True
                , fragment = 0.5
                , bounds = ( { x = -2, y = -1.2 }, { x = 6, y = 6 } )
            }
    in
    { t
        | rules =
            [ star1, star2, star3, sub1, sub2, sub3 ]
        , open =
            [ flower ]
    }


prismaticPentagonalTess : Tess
prismaticPentagonalTess =
    let
        prism1 =
            { r
                | anchor = pri
                , additions =
                    [ { pri | col = Quart } |> tr (pri |> pt 1 |> neg)
                    , { pri | col = Quart } |> tr (pri |> pt 1)
                    ]
                , bounds = ( { x = -1.5, y = 0 }, { x = 4, y = 1.5 } )
            }

        prism2 =
            { r
                | anchor = { pri | col = Quart }
                , additions =
                    [ pri |> tr (pri |> pt 1 |> neg)
                    , pri |> tr (pri |> pt 1)
                    ]
                , bounds = ( { x = -1.5, y = 0 }, { x = 4, y = 1.5 } )
            }

        prism3 =
            { r
                | anchor = { pri | col = Secondary }
                , additions =
                    [ { pri | col = Ternary } |> tr (pri |> pt 1 |> neg)
                    , { pri | col = Ternary } |> tr (pri |> pt 1)
                    ]
                , bounds = ( { x = -1.5, y = 0 }, { x = 4, y = 1.5 } )
            }

        up1 =
            { r
                | anchor = pri
                , additions = [ { pri | col = Secondary } |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1.5 }, { x = 1, y = 3 } )
            }

        down1 =
            { r
                | anchor = pri
                , additions = [ { pri | col = Secondary } |> rto 180 |> tr (pri |> pt 3) |> tr (pri |> pt 2) ]
                , bounds = ( { x = -0.3, y = -0.3 }, { x = 2, y = 3 } )
            }

        up2 =
            { r
                | anchor = { pri | col = Secondary }
                , additions = [ pri |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1.5 }, { x = 1, y = 3 } )
            }

        down2 =
            { r
                | anchor = { pri | col = Secondary }
                , additions = [ pri |> rto 180 |> tr (pri |> pt 3) |> tr (pri |> pt 2) ]
                , bounds = ( { x = -0.3, y = -0.3 }, { x = 2, y = 3 } )
            }
    in
    { t
        | rules = [ prism1, prism2, prism3, up1, down1, up2, down2 ]
        , open = [ pri ]
    }



-- Patterns


triakisStarTess : Tess
triakisStarTess =
    let
        hexTile =
            { r
                | anchor = hex
                , additions =
                    [ hex |> tr (hex |> pt 4 |> neg)
                    , hex |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , hex |> tr (hex |> pt 2)
                    , hex |> tr (hex |> pt 4)
                    , hex |> tr (hex |> pt 1 |> neg) |> tr { x = 0, y = 1 }
                    , hex |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -1.6, y = -2 }, { x = 5, y = 5 } )
            }

        hexB =
            hex |> sc (2 * cos (degrees 30))

        subRule1 =
            { r
                | anchor = hexB
                , additions =
                    [ ois |> st 2
                    , { ois | col = Secondary } |> st 1 |> rto -90 |> tr (hexB |> pt 1)
                    , ois |> st 2 |> rto -60 |> tr (hexB |> pt 1)
                    , { ois | col = Secondary } |> st 1 |> rto -150 |> tr (hexB |> pt 2)
                    , ois |> st 2 |> rto -120 |> tr (hexB |> pt 2)
                    , { ois | col = Secondary } |> st 1 |> rto 150 |> tr (hexB |> pt 3)
                    , ois |> st 2 |> rto 180 |> tr (hexB |> pt 3)
                    , { ois | col = Secondary } |> st 1 |> rto 90 |> tr (hexB |> pt 4)
                    , ois |> st 2 |> rto 120 |> tr (hexB |> pt 4)
                    , { ois | col = Secondary } |> st 1 |> rto 30 |> tr (hexB |> pt 5)
                    , ois |> st 2 |> rto 60 |> tr (hexB |> pt 5)
                    , { ois | col = Secondary } |> st 1 |> rto -30
                    , { ois | col = Ternary } |> st 1 |> rto 30
                    , { ois | col = Ternary } |> st 1 |> rto -30 |> tr (hexB |> pt 1)
                    , { ois | col = Ternary } |> st 1 |> rto -90 |> tr (hexB |> pt 2)
                    , { ois | col = Ternary } |> st 1 |> rto -150 |> tr (hexB |> pt 3)
                    , { ois | col = Ternary } |> st 1 |> rto 150 |> tr (hexB |> pt 4)
                    , { ois | col = Ternary } |> st 1 |> rto 90 |> tr (hexB |> pt 5)
                    ]
                , bounds = ( { x = 0, y = -0.6 }, { x = 3, y = 3 } )
                , subdivide = True
                , rotatable = False
            }
    in
    { t
        | rules = [ hexTile, subRule1 ]
        , open = [ hex ]
        , scale = 15
    }


rhombileStarTess : Tess
rhombileStarTess =
    let
        hexTile =
            { r
                | anchor = hex
                , additions =
                    [ hex |> tr (hex |> pt 4 |> neg)
                    , hex |> tr (hex |> pt 1) |> tr { x = 0, y = -1 }
                    , hex |> tr (hex |> pt 2)
                    , hex |> tr (hex |> pt 4)
                    , hex |> tr (hex |> pt 1 |> neg) |> tr { x = 0, y = 1 }
                    , hex |> tr (hex |> pt 2 |> neg)
                    ]
                , bounds = ( { x = -1.6, y = -2 }, { x = 5, y = 5 } )
            }

        hexB =
            hex |> sc 2

        subRule1 =
            { r
                | anchor = hexB
                , additions =
                    [ { rho | col = Ternary } |> rto 30
                    , { rho | col = Ternary } |> rto -30 |> tr (pt 1 hexB)
                    , { rho | col = Ternary } |> rto -90 |> tr (pt 2 hexB)
                    , { rho | col = Ternary } |> rto -150 |> tr (pt 3 hexB)
                    , { rho | col = Ternary } |> rto 150 |> tr (pt 4 hexB)
                    , { rho | col = Ternary } |> rto 90 |> tr (pt 5 hexB)
                    , rho |> rto 90 |> tr (rho |> rto 30 |> pt 2)
                    , { rho | col = Secondary } |> rto 30 |> tr (hexB |> pt 1) |> tr (rho |> rto -30 |> pt 2)
                    , rho |> rto -30 |> tr (hexB |> pt 2) |> tr (rho |> rto -90 |> pt 2)
                    , { rho | col = Secondary } |> rto -90 |> tr (hexB |> pt 3) |> tr (rho |> rto -150 |> pt 2)
                    , rho |> rto -150 |> tr (hexB |> pt 4) |> tr (rho |> rto 150 |> pt 2)
                    , { rho | col = Secondary } |> rto 150 |> tr (hexB |> pt 5) |> tr (rho |> rto 90 |> pt 2)
                    ]
                , bounds = ( { x = 0, y = -0.7 }, { x = 3.5, y = 3.5 } )
                , subdivide = True
                , rotatable = False
            }
    in
    { t
        | rules = [ hexTile, subRule1 ]
        , open = [ hex ]
        , scale = 15
    }
