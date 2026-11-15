module Main exposing (main)

import Browser
import Browser.Events exposing (onAnimationFrame)
import Canvas exposing (Point, group, lineTo, path, rect, shapes)
import Canvas.Settings exposing (fill, stroke)
import Canvas.Settings.Advanced exposing (transform, translate)
import Color exposing (black, rgba)
import Complex exposing (divideByReal)
import Epicycles exposing (Epicycle, render, step)
import FFT exposing (fft)
import List exposing (length)
import List.Extra


type alias Model =
    { epicycles : List Epicycle, traced : List Point }


type Msg
    = Tick


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }


subscriptions : Model -> Sub Msg
subscriptions _ =
    onAnimationFrame (\_ -> Tick)


square =
    [ ( 2, 2 ), ( 2, 3 / 2 ), ( 2, 1 ), ( 2, 1 / 2 ), ( 2, 0 ), ( 2, -1 / 2 ), ( 2, -1 ), ( 2, -3 / 2 ), ( 2, -2 ), ( 3 / 2, -2 ), ( 1, -2 ), ( 1 / 2, -2 ), ( 0, -2 ), ( -1 / 2, -2 ), ( -1, -2 ), ( -3 / 2, -2 ), ( -2, -2 ), ( -2, -3 / 2 ), ( -2, -1 ), ( -2, -1 / 2 ), ( -2, 0 ), ( -2, 1 / 2 ), ( -2, 1 ), ( -2, 3 / 2 ), ( -2, 2 ), ( -3 / 2, 2 ), ( -1, 2 ), ( -1 / 2, 2 ), ( 0, 2 ), ( 1 / 2, 2 ), ( 1, 2 ), ( 3 / 2, 2 ) ]
        |> List.map (\( x, y ) -> { re = x * 100, im = y * 100 })


init _ =
    let
        f x =
            x

        ( domainMin, domainMax ) =
            ( -200, 200 )

        sampleCount =
            32

        sampleDomain =
            List.Extra.iterate
                (\x ->
                    if x < domainMax then
                        Just (x + (domainMax - domainMin) / (sampleCount - 1))

                    else
                        Nothing
                )
                domainMin

        samples =
            -- Debug.log "samples" <| List.map (\x -> { re = x, im = f x }) sampleDomain
            square

        transformed =
            Debug.log "fft" (fft samples |> List.map (divideByReal (length samples |> toFloat)))

        ordered =
            List.drop (sampleCount // 2) transformed ++ List.take (sampleCount // 2) transformed

        withFreqs =
            List.indexedMap (\i freq -> Debug.log "withFreqs" ( i - sampleCount // 2, freq )) ordered

        epicycles =
            List.map
                (\( freq, { re, im } ) ->
                    { x = re
                    , y = im
                    , rotationSpeed =
                        toFloat freq
                            * (2 * pi)
                            / 1000
                    }
                )
                (List.sortBy (Tuple.second >> Complex.abs >> negate) withFreqs)

        -- epicycles =
        --     [ { x = -50, y = -30, rotationSpeed = -0.01 }, { x = 20, y = 100, rotationSpeed = 0.03 } ]
    in
    ( { epicycles = epicycles, traced = [] }, Cmd.none )


update _ model =
    ( { model | epicycles = step model.epicycles, traced = List.take 1000 ((render model.epicycles |> Tuple.second) :: model.traced) }, Cmd.none )


view model =
    let
        width =
            500

        height =
            500
    in
    Canvas.toHtml ( width, height )
        []
        [ shapes [ fill Color.white ] [ rect ( 0, 0 ) width height ]
        , group [ transform [ translate (width / 2) (height / 2) ] ]
            [ render model.epicycles |> Tuple.first
            , shapes [ fill <| rgba 1 1 1 0, stroke black ]
                (case model.traced of
                    [] ->
                        []

                    p :: ps ->
                        [ path p (List.map lineTo ps) ]
                )
            ]
        ]
