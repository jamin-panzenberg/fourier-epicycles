module Main exposing (main)

import Browser
import Browser.Events exposing (onAnimationFrame, onResize)
import Canvas exposing (Point, group, lineTo, path, rect)
import Canvas.Settings exposing (fill, stroke)
import Canvas.Settings.Advanced exposing (transform, translate)
import Color exposing (Color, black, blue, red, rgba, toRgba)
import Complex exposing (divideByReal)
import Epicycles exposing (Epicycle, step)
import FFT exposing (fft)
import Html exposing (Html)
import Html.Events exposing (on, onMouseDown, onMouseUp)
import Json.Decode
import List exposing (length)
import List.Extra



{- TODO
   fade trace out until just before loop
   check visibility to stop waiting for mouse up when page changes
   sample uniformly from jump to end (drawing three sides of a square should give the same results as drawing four)
   multiple paths
   options to control speed, zoom, follow, disable circles
   upload SVG
   clean up code
-}


type alias Model =
    { epicycles : Maybe (List Epicycle)
    , isMouseDown : Bool
    , drawn : List ( Int, Int )
    , traced : List Point
    , width : Int
    , height : Int
    }


type Msg
    = Tick (List Epicycle)
    | MouseDown
    | MouseUp
    | MouseMoved { offsetX : Int, offsetY : Int }
    | Resize Int Int


main : Program { width : Int, height : Int } Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }


subscriptions : Model -> Sub Msg
subscriptions model =
    let
        resizeSub =
            onResize (\w h -> Resize w h)
    in
    case model.epicycles of
        Nothing ->
            resizeSub

        Just epicycles ->
            Sub.batch [ resizeSub, onAnimationFrame (\_ -> Tick epicycles) ]


square =
    [ ( 2, 2 ), ( 2, 3 / 2 ), ( 2, 1 ), ( 2, 1 / 2 ), ( 2, 0 ), ( 2, -1 / 2 ), ( 2, -1 ), ( 2, -3 / 2 ), ( 2, -2 ), ( 3 / 2, -2 ), ( 1, -2 ), ( 1 / 2, -2 ), ( 0, -2 ), ( -1 / 2, -2 ), ( -1, -2 ), ( -3 / 2, -2 ), ( -2, -2 ), ( -2, -3 / 2 ), ( -2, -1 ), ( -2, -1 / 2 ), ( -2, 0 ), ( -2, 1 / 2 ), ( -2, 1 ), ( -2, 3 / 2 ), ( -2, 2 ), ( -3 / 2, 2 ), ( -1, 2 ), ( -1 / 2, 2 ), ( 0, 2 ), ( 1 / 2, 2 ), ( 1, 2 ), ( 3 / 2, 2 ) ]
        |> List.concatMap (List.repeat 50)
        |> List.map (\( x, y ) -> { re = x * 100, im = y * 100 })


init : { width : Int, height : Int } -> ( Model, Cmd Msg )
init { width, height } =
    ( { epicycles = Nothing
      , isMouseDown = False
      , drawn = []
      , traced = []
      , width = width
      , height = height
      }
    , Cmd.none
    )


calculateEpicycles : List Point -> Int -> Int -> List Epicycle
calculateEpicycles drawn width height =
    let
        points =
            List.map (\( x, y ) -> { re = x - toFloat width / 2, im = y - toFloat height / 2 }) drawn

        sampleIndicesToKeep =
            points
                |> List.indexedMap (\i p -> round (toFloat i * ((toFloat <| List.length points - 1) / (toFloat sampleCount - 1))))

        samples =
            points
                |> List.indexedMap (\i p -> ( i, p ))
                |> List.filterMap
                    (\( i, p ) ->
                        if List.member i sampleIndicesToKeep then
                            Just p

                        else
                            Nothing
                    )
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
    in
    epicycles


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Tick epicycles ->
            ( { model | epicycles = Just <| step epicycles, traced = List.take 1000 (Epicycles.endpoint epicycles :: model.traced) }, Cmd.none )

        MouseDown ->
            ( { model | isMouseDown = True, drawn = [], traced = [], epicycles = Nothing }, Cmd.none )

        MouseUp ->
            let
                newEpicycles =
                    calculateEpicycles (drawnToPeriodic model.drawn) model.width model.height

                ( zeroFreq, rest ) =
                    List.partition (\e -> e.rotationSpeed == 0) newEpicycles
            in
            ( { model | isMouseDown = False, epicycles = Just <| zeroFreq ++ rest }, Cmd.none )

        MouseMoved { offsetX, offsetY } ->
            if model.isMouseDown then
                ( { model | drawn = ( offsetX, offsetY ) :: model.drawn }, Cmd.none )

            else
                ( model, Cmd.none )

        Resize w h ->
            ( { model | width = w, height = h, drawn = [], traced = [], epicycles = Nothing }, Cmd.none )


mouseMoveDecoder : Json.Decode.Decoder Msg
mouseMoveDecoder =
    Json.Decode.map2 (\x y -> MouseMoved { offsetX = x, offsetY = y })
        (Json.Decode.field "offsetX" Json.Decode.int)
        (Json.Decode.field "offsetY" Json.Decode.int)


drawnToPeriodic : List ( Int, Int ) -> List Point
drawnToPeriodic drawn =
    List.map (\( x, y ) -> ( toFloat x, toFloat y )) (drawn ++ List.take 1 drawn)


view : Model -> Html Msg
view model =
    Canvas.toHtml ( model.width, model.height )
        [ onMouseDown MouseDown, onMouseUp MouseUp, on "mousemove" mouseMoveDecoder ]
        [ Canvas.shapes [ fill Color.white ] [ rect ( 0, 0 ) (toFloat model.width) (toFloat model.height) ]
        , group [ transform [ translate (toFloat model.width / 2) (toFloat model.height / 2) ] ]
            ((case model.epicycles of
                Nothing ->
                    []

                Just [] ->
                    []

                Just (zeroFreq :: epicycles) ->
                    let
                        { circles, lines } =
                            Epicycles.shapes epicycles
                    in
                    [ group [ transform [ translate zeroFreq.x zeroFreq.y ] ]
                        [ Canvas.shapes [ fill transparent, stroke <| setOpacity black 0.5 ] circles
                        , Canvas.shapes [ stroke <| setOpacity red 0.5 ] lines
                        ]
                    ]
             )
                ++ [ Canvas.shapes [ fill transparent, stroke black ]
                        (case model.traced of
                            [] ->
                                []

                            p :: ps ->
                                [ path p (List.map lineTo ps) ]
                        )
                   ]
            )
        , Canvas.shapes
            [ fill transparent
            , stroke
                (if model.epicycles == Nothing then
                    blue

                 else
                    setOpacity blue 0.5
                )
            ]
            (case drawnToPeriodic model.drawn of
                [] ->
                    []

                p :: ps ->
                    [ path p (List.map lineTo ps) ]
            )
        ]


setOpacity : Color -> Float -> Color
setOpacity c a =
    let
        { red, green, blue } =
            toRgba c
    in
    rgba red green blue a


transparent : Color
transparent =
    rgba 1 1 1 0
