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
import Html exposing (Html)
import Html.Events exposing (on, onMouseDown, onMouseUp)
import Json.Decode
import List exposing (length)
import List.Extra



{- TODO
   distinguish components visually (color, alpha)
   fade trace out until just before loop
   check visibility to stop waiting for mouse up when page changes
   minify 0 Hz component?
   find optimal sample count (current appraoch with modBy might be weird given the next lowest power of 2)
   sample uniformly from jump to end (drawing three sides of a square should give the same results as drawing four)
   make it fullscreen
   multiple paths
   options to control speed, zoom, follow, disable circles
   upload SVG
   clean up code
-}


type alias Model =
    { epicycles : List Epicycle
    , isMouseDown : Bool
    , drawn : List ( Int, Int )
    , traced : List Point
    }


type Msg
    = Tick
    | MouseDown
    | MouseUp
    | MouseMoved { offsetX : Int, offsetY : Int }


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
        |> List.concatMap (List.repeat 50)
        |> List.map (\( x, y ) -> { re = x * 100, im = y * 100 })


init : flags -> ( Model, Cmd Msg )
init _ =
    ( { epicycles = []
      , isMouseDown = False
      , drawn = []
      , traced = []
      }
    , Cmd.none
    )


calculateEpicycles : List Point -> List Epicycle
calculateEpicycles drawn =
    let
        -- f x =
        --     x
        -- ( domainMin, domainMax ) =
        --     ( -200, 200 )
        -- sampleCount =
        --     32
        -- sampleDomain =
        --     List.Extra.iterate
        --         (\x ->
        --             if x < domainMax then
        --                 Just (x + (domainMax - domainMin) / (sampleCount - 1))
        --             else
        --                 Nothing
        --         )
        --         domainMin
        points =
            -- square
            List.map (\( x, y ) -> { re = x - width / 2, im = y - height / 2 }) drawn

        samples =
            points
                |> List.Extra.removeIfIndex (\i -> modBy (List.length points // sampleCount) i /= 0)
                |> List.take sampleCount

        sampleCount =
            logBase 2 (List.length points |> toFloat)
                |> floor
                |> (\n -> 2 ^ n)

        transformed =
            fft samples |> List.map (divideByReal (sampleCount |> toFloat))

        ordered =
            List.drop (sampleCount // 2) transformed ++ List.take (sampleCount // 2) transformed

        withFreqs =
            List.indexedMap (\i freq -> ( i - sampleCount // 2, freq )) ordered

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
    epicycles


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Tick ->
            ( { model | epicycles = step model.epicycles, traced = List.take 1000 ((render model.epicycles |> Tuple.second) :: model.traced) }, Cmd.none )

        MouseDown ->
            ( { model | isMouseDown = True, drawn = [], traced = [], epicycles = [] }, Cmd.none )

        MouseUp ->
            ( { model | isMouseDown = False, epicycles = calculateEpicycles (drawnToPeriodic model.drawn) }, Cmd.none )

        MouseMoved { offsetX, offsetY } ->
            if model.isMouseDown then
                ( { model | drawn = ( offsetX, offsetY ) :: model.drawn }, Cmd.none )

            else
                ( model, Cmd.none )


mouseMoveDecoder : Json.Decode.Decoder Msg
mouseMoveDecoder =
    Json.Decode.map2 (\x y -> MouseMoved { offsetX = x, offsetY = y })
        (Json.Decode.field "offsetX" Json.Decode.int)
        (Json.Decode.field "offsetY" Json.Decode.int)


drawnToPeriodic : List ( Int, Int ) -> List Point
drawnToPeriodic drawn =
    List.map (\( x, y ) -> ( toFloat x, toFloat y )) (drawn ++ List.take 1 drawn)


width =
    500


height =
    500


view : Model -> Html Msg
view model =
    Canvas.toHtml ( width, height )
        [ onMouseDown MouseDown, onMouseUp MouseUp, on "mousemove" mouseMoveDecoder ]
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
        , shapes [ fill <| rgba 1 1 1 0, stroke black ]
            (case drawnToPeriodic model.drawn of
                [] ->
                    []

                p :: ps ->
                    [ path p (List.map lineTo ps) ]
            )
        ]
