module Epicycles exposing (..)

import Canvas exposing (Renderable, circle, lineTo, path, shapes)
import Canvas.Settings exposing (fill, stroke)
import Color


type alias Epicycle =
    { x : Float, y : Float, rotationSpeed : Float }


step : List Epicycle -> List Epicycle
step vectors =
    List.map
        (\{ x, y, rotationSpeed } ->
            let
                newX =
                    x * cos rotationSpeed - y * sin rotationSpeed

                newY =
                    x * sin rotationSpeed + y * cos rotationSpeed
            in
            { rotationSpeed = rotationSpeed, x = newX, y = newY }
        )
        vectors


render : List Epicycle -> ( Renderable, ( Float, Float ) )
render vectors =
    let
        folded =
            List.foldl
                (\{ x, y } { canvasPos, centers } ->
                    { canvasPos = ( Tuple.first canvasPos + x, Tuple.second canvasPos + y ), centers = centers ++ [ canvasPos ] }
                )
                { canvasPos = ( 0, 0 ), centers = [] }
                vectors

        line pos1 pos2 =
            path pos1 [ lineTo pos2 ]
    in
    ( shapes [ fill <| Color.rgba 1 1 1 0, stroke Color.black ]
        (List.map2 (\center { x, y } -> [ circle center (sqrt (x * x + y * y)), line center ( Tuple.first center + x, Tuple.second center + y ) ])
            folded.centers
            vectors
            |> List.concat
        )
    , folded.canvasPos
    )
