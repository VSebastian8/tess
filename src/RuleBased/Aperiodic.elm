module RuleBased.Aperiodic exposing (..)

import Polygon exposing (..)
import Rule exposing (..)
import Shape exposing (..)
import Shapes exposing (..)
import Tess exposing (Tess, t)
import Util exposing (..)


aperiodicTesselations : List ( String, Tess )
aperiodicTesselations =
    [ ( "Penrose T2 Sun", penroseSunTess )
    , ( "Penrose T2 Star", penroseStarTess )
    ]


penroseSunTess : Tess
penroseSunTess =
    let
        kiteSub =
            { r
                | anchor = hkit
                , additions = []
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        dartSub =
            { r
                | anchor = hdrt
                , additions = []
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        scal =
            30
    in
    { t
        | rules = [ kiteSub, dartSub ]
        , open =
            [ hkit |> sc scal
            , hkit |> rto -36 |> sc scal
            , hkit |> rto -72 |> sc scal
            , hkit |> rto -108 |> sc scal
            , hkit |> rto -144 |> sc scal
            , hkit |> rto 180 |> sc scal
            , hkit |> rto 144 |> sc scal
            , hkit |> rto 108 |> sc scal
            , hkit |> rto 72 |> sc scal
            , hkit |> rto 36 |> sc scal
            ]
    }


penroseStarTess : Tess
penroseStarTess =
    let
        kiteSub =
            { r
                | anchor = hkit
                , additions = []
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        dartSub =
            { r
                | anchor = hdrt
                , additions = []
                , bounds = ( { x = 0, y = 0 }, { x = 1, y = 1 } )
            }

        scal =
            10
    in
    { t
        | rules = [ kiteSub, dartSub ]
        , open =
            [ hdrt |> sc scal
            , hdrt |> st 1 |> rto -36 |> sc scal
            , hdrt |> rto -72 |> sc scal
            , hdrt |> st 1 |> rto -108 |> sc scal
            , hdrt |> rto -144 |> sc scal
            , hdrt |> st 1 |> rto 180 |> sc scal
            , hdrt |> rto 144 |> sc scal
            , hdrt |> st 1 |> rto 108 |> sc scal
            , hdrt |> rto 72 |> sc scal
            , hdrt |> st 1 |> rto 36 |> sc scal
            ]
    }
