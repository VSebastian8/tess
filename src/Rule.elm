module Rule exposing (..)

import Html exposing (Html)
import Polygon exposing (..)
import Shape exposing (..)
import Shapes exposing (squ)
import String exposing (fromFloat)
import Svg exposing (svg)
import Svg.Attributes exposing (height, viewBox, width)
import Util exposing (..)


type alias Rule =
    { anchor : Shape
    , additions : List Shape
    , rotatable : Bool
    , subdivide : Bool
    , fragment : Float
    , bounds : ( Point, Point )
    }


r : Rule
r =
    { anchor = squ
    , additions = []
    , rotatable = True
    , subdivide = False
    , fragment = 1
    , bounds = ( { x = -5, y = -5 }, { x = 10, y = 10 } )
    }


applies : Rule -> Shape -> Bool
applies rule p =
    (if rule.subdivide then
        True

     else
        rule.anchor.scale == p.scale
    )
        && (if rule.rotatable then
                eq2 rule.anchor p

            else
                eq rule.anchor p
           )


renderRule : Rule -> Html msg
renderRule { anchor, additions, bounds, subdivide } =
    let
        ( tl1, br1 ) =
            bounds

        tl =
            sub tl1 { x = 0.4, y = 0.4 }

        br =
            add br1 { x = 0.8, y = 0.8 }

        anchorSvgs =
            [ polygonSvg (rescale anchor).poly 1 { x = 0, y = 0 } anchor.col 0.08, pointSvg anchor.centre 1 { x = 0, y = 0 } 0.04 ]

        extraAnchor =
            strokePolygonSvg (rescale anchor).poly 1 { x = 0, y = 0 } 0.08

        addSvgs =
            additions
                |> List.map rescale
                |> List.concatMap
                    (\addition ->
                        [ polygonSvg addition.poly 1 { x = 0, y = 0 } addition.col 0.04
                        , pointSvg addition.centre 1 { x = 0, y = 0 } 0.04
                        ]
                    )
    in
    svg
        [ viewBox (fromFloat tl.x ++ " " ++ fromFloat tl.y ++ " " ++ fromFloat br.x ++ " " ++ fromFloat br.y)
        , width "200"
        , height "200"
        ]
        (if subdivide then
            anchorSvgs ++ addSvgs ++ [ extraAnchor ]

         else
            addSvgs ++ anchorSvgs
        )
