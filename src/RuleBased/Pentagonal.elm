module RuleBased.Pentagonal exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Shapes exposing (..)
import Tess exposing (Tess, t)
import Util exposing (..)


pentagonalTesselations : List ( String, Tess )
pentagonalTesselations =
    [ ( "2-Dual Isohedral", twoIsoTess )
    , ( "3-Dual Isohedral", threeIsoTess )
    , ( "4-Dual Isohedral", fourIsoTess )
    , ( "5-Dual Isohedral", fiveIsoTess )
    ]


twoIsoTess : Tess
twoIsoTess =
    let
        down =
            { r
                | anchor = pri
                , additions = [ pri |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1 }, { x = 1, y = 3 } )
            }

        crown =
            { r
                | anchor = pri
                , additions = [ { car | col = Secondary } |> rto -30 |> tr (pri |> pt 4), { car | col = Ternary } |> rto 30 |> tr (pri |> pt 3) ]
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 3 } )
            }

        turn =
            { r
                | anchor = pri
                , additions = [ pri |> rto 90 |> tr (pri |> pt 3) |> tr { x = 0, y = 1 + (pri |> pt 1).x } ]
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 4 } )
            }
    in
    { t | rules = [ down, crown, turn ], open = [ pri ], size = 25, margin = ( 3, 3 ) }


threeIsoTess : Tess
threeIsoTess =
    let
        down =
            { r
                | anchor = pri
                , additions = [ pri |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1.2 }, { x = 1.5, y = 2.5 } )
            }

        crowd =
            { r
                | anchor = pri
                , additions =
                    [ { car | col = Secondary } |> rto -150 |> tr (pri |> pt 4)
                    , { car | col = Secondary } |> rto 150 |> tr (pri |> pt 2) |> tr (car |> rto -30 |> pt 1)
                    , { flr | col = Ternary } |> st 3 |> rto -30 |> sc (sqrt 2 * 2 * cos (degrees 75)) |> tr (pri |> pt 4)
                    ]
                , bounds = ( { x = -1.35, y = 0 }, { x = 4, y = 2 } )
            }

        petal =
            { r
                | anchor = { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75))
                , additions =
                    [ { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75)) |> rto -60
                    , pri |> st 3 |> tr (flr |> sc (sqrt 2 * 2 * cos (degrees 75)) |> pt 4)
                    ]
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 3 } )
            }
    in
    { t | rules = [ down, crowd, petal ], open = [ { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75)) ], size = 15, margin = ( 1, 1 ) }


fourIsoTess : Tess
fourIsoTess =
    let
        down1 =
            { r
                | anchor = pri
                , additions = [ pri |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1.5 }, { x = 1.3, y = 3 } )
            }

        turn1 =
            { r
                | anchor = pri
                , additions =
                    [ pri |> rto 180 |> tr (pri |> pt 3) |> tr (pri |> pt 2)
                    , { car | col = Quart } |> rto -30 |> tr (pri |> pt 4)
                    , { car | col = Ternary } |> st 2 |> rto -90
                    , { car | col = Secondary } |> st 3 |> rto -60 |> tr (car |> st 2 |> rto -90 |> pt 0)
                    ]
                , bounds = ( { x = -2.2, y = 0 }, { x = 4, y = 3 } )
            }

        down2 =
            { r
                | anchor = pri |> sz 2 |> sc 0.5
                , additions = [ pri |> sz 2 |> sc 0.5 |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1.5 }, { x = 1.3, y = 3 } )
            }

        turn2 =
            { r
                | anchor = pri |> sz 2 |> sc 0.5
                , additions =
                    [ pri |> sz 2 |> sc 0.5 |> rto 180 |> tr (pri |> pt 3) |> tr (pri |> pt 4)
                    , { car | col = Quart } |> rto 30 |> tr (pri |> pt 3)
                    , { car | col = Ternary } |> st 4 |> tr (pri |> pt 1)
                    , { car | col = Secondary } |> st 3 |> tr (car |> st 4 |> pt 1) |> tr (pri |> pt 1)
                    ]
                , bounds = ( { x = -0.5, y = 0 }, { x = 4, y = 3 } )
            }

        slide1 =
            { r
                | anchor = { car | col = Secondary } |> st 2
                , additions =
                    [ pri |> sz 2 |> sc 0.5 |> st 4 |> rto -60 |> tr (car |> st 1 |> tr { x = -1, y = 0 } |> pt 0)
                    ]
                , rotatable = False
                , bounds = ( { x = -2.5, y = 0 }, { x = 3.8, y = 2 } )
            }

        slide2 =
            { r
                | anchor = { car | col = Secondary } |> st 1
                , additions =
                    [ pri |> st 1 |> rto -90 |> tr (car |> rto -120 |> pt 2)
                    ]
                , rotatable = False
                , bounds = ( { x = -2.5, y = 0 }, { x = 3.8, y = 2 } )
            }

        slide3 =
            { r
                | anchor = { car | col = Secondary } |> rto -30
                , additions =
                    [ pri |> sz 2 |> sc 0.5 |> rto 30 |> tr (car |> st 3 |> rto 30 |> tr (car |> rto -30 |> pt 1) |> pt 4)
                    ]
                , rotatable = False
                , bounds = ( { x = -0.6, y = -0.5 }, { x = 3.8, y = 2 } )
            }

        slide4 =
            { r
                | anchor = { car | col = Secondary } |> st 3 |> rto 30
                , additions =
                    [ pri |> st 2 |> rto 30 |> tr (car |> rto -30 |> tr (car |> st 3 |> rto 30 |> pt 4 |> mul 2) |> pt 1)
                    ]
                , rotatable = False
                , bounds = ( { x = 0, y = -1 }, { x = 3.8, y = 2 } )
            }
    in
    { t | rules = [ down1, turn1, turn2, down2, slide1, slide3, slide2, slide4 ], open = [ pri ], size = 25, margin = ( 3, 3 ) }


fiveIsoTess : Tess
fiveIsoTess =
    let
        down1 =
            { r
                | anchor = { pri | col = Secondary }
                , additions = [ { pri | col = Ternary } |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1.2 }, { x = 1.5, y = 2.5 } )
            }

        down2 =
            { r
                | anchor = { pri | col = Ternary }
                , additions = [ { pri | col = Secondary } |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1.2 }, { x = 1.5, y = 2.5 } )
            }

        crown =
            { r
                | anchor = { pri | col = Ternary }
                , additions =
                    [ { car | col = Quart } |> rto -150 |> tr (pri |> pt 4)
                    , { car | col = Quart } |> rto 150 |> tr (pri |> pt 2) |> tr (car |> rto -30 |> pt 1)
                    , flr |> st 3 |> rto -30 |> sc (sqrt 2 * 2 * cos (degrees 75)) |> tr (pri |> pt 4)
                    ]
                , bounds = ( { x = -1.35, y = 0 }, { x = 4, y = 2 } )
            }

        petal =
            { r
                | anchor = flr |> sc (sqrt 2 * 2 * cos (degrees 75))
                , additions =
                    [ flr |> sc (sqrt 2 * 2 * cos (degrees 75)) |> rto -60
                    , { pri | col = Ternary } |> st 3 |> tr (flr |> sc (sqrt 2 * 2 * cos (degrees 75)) |> pt 4)
                    ]
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 3 } )
            }

        split =
            { r
                | anchor = { pri | col = Secondary }
                , additions =
                    [ { car | col = Ternary } |> st 3 |> rto 90 |> tr (pri |> pt 2)
                    , { pri | col = Secondary } |> st 3 |> rto 30 |> tr (pri |> pt 3)
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 2.5, y = 2.5 } )
            }
    in
    { t | rules = [ petal, down1, crown, down2, split ], open = [ flr |> sc (sqrt 2 * 2 * cos (degrees 75)) ], size = 15, margin = ( 3, 3 ) }
