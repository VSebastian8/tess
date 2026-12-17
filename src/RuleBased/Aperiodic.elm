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
    ]


penroseSunTess : Tess
penroseSunTess =
    let
        kite1 =
            { r
                | anchor = pri
                , additions = [ pri |> rto 180 |> tr (pri |> pt 1) ]
                , bounds = ( { x = 0, y = -1 }, { x = 1, y = 3 } )
            }
    in
    { t | rules = [ kite1 ], open = [], size = 25, margin = ( 3, 3 ) }
