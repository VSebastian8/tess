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
    in
    { t
        | rules = [ kiteSub, dartSub ]
        , open =
            [ hkit
            , hkit |> rto -36
            , hkit |> rto -72
            , hkit |> rto -108
            , hkit |> rto -144
            , hkit |> rto 180
            , hkit |> rto 144
            , hkit |> rto 108
            , hkit |> rto 72
            , hkit |> rto 36
            ]
        , scale = 1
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
    in
    { t
        | rules = [ kiteSub, dartSub ]
        , open =
            [ hdrt |> rto 90
            , hdrt |> st 1 |> rto 54
            , hdrt |> rto 18
            , hdrt |> st 1 |> rto -18
            , hdrt |> rto -54
            , hdrt |> st 1 |> rto -90
            , hdrt |> rto -126
            , hdrt |> st 1 |> rto -162
            , hdrt |> rto 162
            , hdrt |> st 1 |> rto 126
            ]
        , scale = 0.8
    }
