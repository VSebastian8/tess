module RuleBased.Aperiodic exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Shapes exposing (..)
import Tess exposing (Tess, t)
import Util exposing (..)


aperiodicTesselations : List ( String, Tess )
aperiodicTesselations =
    [ ( "Penrose P2 Sun", penroseSunTess )
    , ( "Penrose P2 Star", penroseStarTess )
    ]


penroseSunTess : Tess
penroseSunTess =
    let
        gen =
            7

        scal =
            0.618 ^ gen

        hkitR =
            hkit

        hkitL =
            hkit |> sz 2 |> sc 0.5

        hdrtR =
            hdrt

        hdrtL =
            hdrt |> sz 2 |> sc 0.5

        kiteSubR =
            { r
                | anchor = hkitR
                , additions =
                    [ hkitR |> rto 108 |> sc 0.618 |> tr (hkit |> pt 2)
                    , hkitL |> rto 144 |> sc 0.618 |> tr (hkit |> pt 2)
                    , { hdrtR | col = Secondary } |> sc 0.618
                    ]
                , subdivide = True
                , fragment = scal
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        kiteSubL =
            { r
                | anchor = hkitL
                , additions =
                    [ hkitL |> rto -108 |> sc 0.618 |> tr (hkit |> pt 1)
                    , hkitR |> rto -144 |> sc 0.618 |> tr (hkit |> pt 1)
                    , { hdrtL | col = Secondary } |> st 1 |> sc 0.618
                    ]
                , fragment = 0.5 * scal
                , subdivide = True
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        dartSubR =
            { r
                | anchor = { hdrtR | col = Secondary }
                , additions =
                    [ { hdrtR | col = Secondary } |> rto -144 |> sc 0.618 |> tr (hdrt |> pt 1)
                    , hkitL |> sc 0.618
                    ]
                , subdivide = True
                , fragment = scal
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        dartSubL =
            { r
                | anchor = { hdrtL | col = Secondary }
                , additions =
                    [ { hdrtL | col = Secondary } |> st 1 |> sc 0.618
                    , hkitR |> rto -144 |> sc 0.618 |> tr (hdrt |> pt 1)
                    ]
                , subdivide = True
                , fragment = 0.5 * scal
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }
    in
    { t
        | rules = [ kiteSubR, kiteSubL, dartSubR, dartSubL ]
        , open =
            [ hkitL
            , hkitR |> rto -36
            , hkitL |> rto -72
            , hkitR |> rto -108
            , hkitL |> rto -144
            , hkitR |> rto 180
            , hkitL |> rto 144
            , hkitR |> rto 108
            , hkitL |> rto 72
            , hkitR |> rto 36
            ]
        , scale = 0.4
    }


penroseStarTess : Tess
penroseStarTess =
    let
        gen =
            7

        scal =
            0.618 ^ gen

        hkitR =
            hkit

        hkitL =
            hkit |> sz 2 |> sc 0.5

        hdrtR =
            hdrt

        hdrtL =
            hdrt |> sz 2 |> sc 0.5

        kiteSubR =
            { r
                | anchor = { hkitR | col = Secondary }
                , additions =
                    [ { hkitR | col = Secondary } |> rto 108 |> sc 0.618 |> tr (hkit |> pt 2)
                    , { hkitL | col = Secondary } |> rto 144 |> sc 0.618 |> tr (hkit |> pt 2)
                    , hdrtR |> sc 0.618
                    ]
                , subdivide = True
                , fragment = scal
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        kiteSubL =
            { r
                | anchor = { hkitL | col = Secondary }
                , additions =
                    [ { hkitL | col = Secondary } |> rto -108 |> sc 0.618 |> tr (hkit |> pt 1)
                    , { hkitR | col = Secondary } |> rto -144 |> sc 0.618 |> tr (hkit |> pt 1)
                    , hdrtL |> st 1 |> sc 0.618
                    ]
                , fragment = 0.5 * scal
                , subdivide = True
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        dartSubR =
            { r
                | anchor = hdrtR
                , additions =
                    [ hdrtR |> rto -144 |> sc 0.618 |> tr (hdrt |> pt 1)
                    , { hkitL | col = Secondary } |> sc 0.618
                    ]
                , subdivide = True
                , fragment = scal
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        dartSubL =
            { r
                | anchor = hdrtL
                , additions =
                    [ hdrtL |> st 1 |> sc 0.618
                    , { hkitR | col = Secondary } |> rto -144 |> sc 0.618 |> tr (hdrt |> pt 1)
                    ]
                , subdivide = True
                , fragment = 0.5 * scal
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }
    in
    { t
        | rules = [ kiteSubR, kiteSubL, dartSubR, dartSubL ]
        , open =
            [ hdrtR |> rto 90
            , hdrtL |> st 1 |> rto 54
            , hdrtR |> rto 18
            , hdrtL |> st 1 |> rto -18
            , hdrtR |> rto -54
            , hdrtL |> st 1 |> rto -90
            , hdrtR |> rto -126
            , hdrtL |> st 1 |> rto -162
            , hdrtR |> rto 162
            , hdrtL |> st 1 |> rto 126
            ]
        , scale = 0.4
    }
