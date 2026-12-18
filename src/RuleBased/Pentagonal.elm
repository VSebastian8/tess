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
                , bounds = ( { x = 0, y = -1.5 }, { x = 1, y = 3 } )
            }

        crown =
            { r
                | anchor = pri
                , additions =
                    [ { car | col = Secondary } |> rto -30 |> tr (pri |> pt 4)
                    , { car | col = Secondary } |> st 3 |> rto 210 |> tr (pri |> pt 4)
                    , { car | col = Ternary } |> rto 30 |> tr (pri |> pt 3)
                    , { car | col = Ternary } |> st 3 |> rto 90 |> tr (pri |> pt 2)
                    ]
                , bounds = ( { x = -1.5, y = 0 }, { x = 4, y = 3 } )
            }

        turn =
            { r
                | anchor = pri
                , additions =
                    [ pri |> rto 90 |> tr (pri |> pt 3) |> tr { x = 0, y = 1 + (pri |> pt 1).x }
                    , pri |> rto -90 |> tr (pri |> pt 3) |> tr { x = 0, y = 1 }
                    ]
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 4 } )
            }
    in
    { t | rules = [ down, crown, turn ], open = [ pri, pri |> rto 180 |> tr (pri |> pt 1) ] }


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
                    , { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75)) |> rto 60
                    , pri |> st 3 |> tr (flr |> sc (sqrt 2 * 2 * cos (degrees 75)) |> pt 4)
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 4 } )
            }
    in
    { t
        | rules = [ down, crowd, petal ]
        , open =
            [ { flr | col = Ternary } |> sc (sqrt 2 * 2 * cos (degrees 75))
            , { flr | col = Ternary } |> rto 180 |> sc (sqrt 2 * 2 * cos (degrees 75))
            ]
        , scale = 45
    }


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
                    [ { car | col = Ternary } |> st 2 |> rto -90
                    , { car | col = Quart } |> st 2 |> rto 0 |> tr (pri |> pt 1)
                    ]
                , bounds = ( { x = -1.5, y = 0 }, { x = 4, y = 1.5 } )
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
                    [ { car | col = Quart } |> sz 2 |> sc 0.5 |> st 4 |> rto -90
                    , { car | col = Ternary } |> sz 2 |> sc 0.5 |> st 4 |> rto 0 |> tr (pri |> pt 1)
                    ]
                , bounds = ( { x = -1.7, y = 0 }, { x = 4, y = 1.5 } )
            }

        up1 =
            { r
                | anchor = pri
                , additions =
                    [ pri |> rto 180 |> tr (pri |> pt 3) |> tr (pri |> pt 2) ]
                , bounds = ( { x = 0, y = 0 }, { x = 2, y = 2.5 } )
            }

        up2 =
            { r
                | anchor = pri |> sz 2 |> sc 0.5
                , additions =
                    [ pri |> sz 2 |> sc 0.5 |> rto 180 |> tr (pri |> pt 3) |> tr (pri |> pt 4) ]
                , bounds = ( { x = -1, y = 0 }, { x = 2, y = 2.5 } )
            }

        car1 =
            { r
                | anchor = { car | col = Ternary } |> st 1
                , additions =
                    [ pri |> tr { x = 1, y = 0 }
                    , { car | col = Secondary } |> rto 240
                    , { car | col = Secondary } |> st 3 |> rto -60 |> tr (car |> rto 240 |> pt 1)
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 3.5 } )
            }

        car2 =
            { r
                | anchor = { car | col = Secondary } |> st 2
                , additions =
                    [ { car | col = Quart } |> sz 2 |> sc 0.5 |> st 2 |> rto -90
                    , { car | col = Ternary } |> sz 2 |> sc 0.5 |> st 2 |> rto 90
                    ]
                , bounds = ( { x = -1, y = -1.7 }, { x = 3, y = 3.5 } )
            }

        car3 =
            { r
                | anchor = { car | col = Ternary } |> sz 2 |> sc 0.5 |> st 2
                , additions =
                    [ pri |> sz 2 |> sc 0.5 |> st 2 |> rto 60 |> tr { x = 1, y = 0 }
                    , { car | col = Secondary } |> sz 2 |> sc 0.5 |> rto -30 |> tr { x = 0, y = 1 }
                    , { car | col = Secondary } |> sz 2 |> sc 0.5 |> st 3 |> rto -150 |> tr { x = 0, y = 1 }
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 4, y = 3.5 } )
            }

        car4 =
            { r
                | anchor = { car | col = Secondary } |> sz 2 |> sc 0.5 |> st 4
                , additions =
                    [ { car | col = Ternary } |> st 4 |> rto -90
                    , { car | col = Quart } |> sz 2 |> sc 0.5 |> st 4 |> rto 90
                    ]
                , bounds = ( { x = -1.2, y = -1.7 }, { x = 3, y = 3.5 } )
            }
    in
    { t | rules = [ down1, up1, turn1, turn2, up2, down2, car1, car2, car3, car4 ], open = [ pri ] }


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
                    , flr |> sc (sqrt 2 * 2 * cos (degrees 75)) |> rto 60
                    , { pri | col = Ternary } |> st 3 |> tr (flr |> sc (sqrt 2 * 2 * cos (degrees 75)) |> pt 4)
                    ]
                , bounds = ( { x = -1, y = -1 }, { x = 3, y = 4 } )
            }

        split =
            { r
                | anchor = { pri | col = Secondary }
                , additions =
                    [ { car | col = Ternary } |> st 3 |> rto 90 |> tr (pri |> pt 2)
                    , { car | col = Ternary } |> st 3 |> rto 210 |> tr (pri |> pt 4)
                    , { pri | col = Secondary } |> st 3 |> rto 30 |> tr (pri |> pt 3)
                    , { pri | col = Secondary } |> st 3 |> rto -90 |> tr (pri |> pt 3)
                    ]
                , bounds = ( { x = -1.35, y = 0 }, { x = 4, y = 2.5 } )
            }

        cars =
            { r
                | anchor = { car | col = Ternary }
                , additions = [ { car | col = Quart } |> st 3 |> rto -120 ]
                , bounds = ( { x = -1.35, y = -1 }, { x = 3, y = 2.5 } )
            }
    in
    { t
        | rules = [ petal, down1, crown, down2, split, cars ]
        , open =
            [ flr |> sc (sqrt 2 * 2 * cos (degrees 75))
            , flr |> rto 180 |> sc (sqrt 2 * 2 * cos (degrees 75))
            ]
        , scale = 45
    }
