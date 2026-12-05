module RuleBased.Pentagonal exposing (..)

import Polygon exposing (..)
import Rules exposing (..)
import Shapes exposing (..)
import Util exposing (..)


pentagonalTesselations : List ( String, Tess )
pentagonalTesselations =
    [ ( "2 Isohedral", twoIsoTess )
    , ( "3 Isohedral", threeIsoTess )
    ]


twoIsoTess : Tess
twoIsoTess =
    let
        down =
            { r
                | anchor = pri
                , additions = [ pri |> rto 180 |> tr (pri |> pt 1) ]
                , rotatable = True
                , bounds = ( { x = 0, y = -1 }, { x = 1, y = 3 } )
            }

        crown =
            { r
                | anchor = pri
                , additions = [ { car | col = Secondary } |> rto -30 |> tr (pri |> pt 4), { car | col = Ternary } |> rto 30 |> tr (pri |> pt 3) ]
                , rotatable = True
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 3 } )
            }

        turn =
            { r
                | anchor = pri
                , additions = [ pri |> rto 90 |> tr (pri |> pt 3) |> tr { x = 0, y = 1 + (pri |> pt 1).x } ]
                , rotatable = True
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
                , rotatable = True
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
                , rotatable = True
                , bounds = ( { x = -1.35, y = 0 }, { x = 4, y = 2 } )
            }

        petal =
            { r
                | anchor = { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75))
                , additions =
                    [ { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75)) |> rto -60
                    , pri |> st 3 |> tr (flr |> sc (sqrt 2 * 2 * cos (degrees 75)) |> pt 4)
                    ]
                , rotatable = True
                , bounds = ( { x = -1, y = 0 }, { x = 3, y = 3 } )
            }
    in
    { t | rules = [ down, crowd, petal ], open = [ { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75)) ], size = 15, margin = ( 1, 1 ) }
