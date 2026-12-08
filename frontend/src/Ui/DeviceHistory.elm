module Ui.DeviceHistory exposing
    ( Metric
    , Model
    , Msg
    , deviceId
    , init
    , metricsOf
    , update
    , view
    )

{-| A device's readings over today / 24 h / 3 d / 7 d, one point per
collection run. Signed flows (battery power/current: + charging, −
discharging) get green and red areas around zero and the energy in/out under
the chart; hovering shows the exact time and value. Same markup, test ids and
text as the closed build's DeviceHistory.
-}

import Api exposing (Reading)
import Dict exposing (Dict)
import Html exposing (Html, b, button, div, option, p, section, select, span, strong, text)
import Html.Attributes exposing (attribute, class, selected, style, type_, value)
import Html.Events exposing (on, onClick, onInput)
import Http
import Json.Decode as D
import Pages.EnergyFlow.Fmt as Fmt
import Pages.EnergyFlow.LocalTime as LocalTime
import Shared exposing (Shared, testid)
import Svg exposing (Svg)
import Svg.Attributes as SA
import Ui.DeviceHistory.Math as M exposing (Point, Range(..))


type alias Metric =
    { key : String, unit : Maybe String }


type Status
    = Loading
    | Failed String
    | Loaded (List Point)


type alias Model =
    { deviceId : String
    , metric : Maybe String
    , range : Range
    , window : { from : Int, to : Int }
    , status : Status
    , hover : Maybe Point
    , seq : Int
    }


type Msg
    = SetMetric String
    | SetRange Range
    | Got Int (Result Http.Error (List Point))
    | Retry
    | Hover (Maybe Float)


deviceId : Model -> String
deviceId m =
    m.deviceId


{-| The numeric metrics of a latest-readings map, for the picker.
-}
metricsOf : Dict String Reading -> List Metric
metricsOf reads =
    Dict.toList reads
        |> List.filter (\( _, r ) -> not (isNaN r.value) && not (isInfinite r.value))
        |> List.map (\( k, r ) -> { key = k, unit = r.unit |> Maybe.andThen (\u -> if u == "" then Nothing else Just u) })


init : Shared -> String -> List Metric -> Maybe String -> ( Model, Cmd Msg )
init shared id metrics default =
    let
        keys =
            List.map .key metrics

        metric =
            case default of
                Just d ->
                    if List.member d keys then
                        Just d

                    else
                        M.pickDefaultMetric keys

                Nothing ->
                    M.pickDefaultMetric keys
    in
    fetch shared { deviceId = id, metric = metric, range = Today, window = { from = 0, to = 0 }, status = Loading, hover = Nothing, seq = 0 }


fetch : Shared -> Model -> ( Model, Cmd Msg )
fetch shared model =
    case model.metric of
        Nothing ->
            ( model, Cmd.none )

        Just metric ->
            let
                w =
                    M.rangeWindow shared.zone model.range shared.now

                seq =
                    model.seq + 1

                extra =
                    case ( w.limit, w.points ) of
                        ( _, Just n ) ->
                            "&points=" ++ String.fromInt n

                        ( Just n, _ ) ->
                            "&limit=" ++ String.fromInt n

                        _ ->
                            ""

                url =
                    "/api/devices/" ++ model.deviceId ++ "/readings?metric=" ++ metric ++ "&from=" ++ String.fromInt w.from ++ "&to=" ++ String.fromInt w.to ++ extra
            in
            ( { model | seq = seq, status = Loading, hover = Nothing, window = { from = w.from, to = w.to } }
            , Api.getJson url (D.list (D.map2 Point (D.field "timestamp" D.int) (D.field "value" D.float))) (Got seq)
            )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg )
update shared msg model =
    case msg of
        SetMetric m ->
            fetch shared { model | metric = Just m }

        SetRange r ->
            fetch shared { model | range = r }

        Retry ->
            fetch shared model

        Got seq res ->
            if seq /= model.seq then
                ( model, Cmd.none )

            else
                case res of
                    Ok pts ->
                        ( { model | status = Loaded (List.sortBy .timestamp pts) }, Cmd.none )

                    Err e ->
                        ( { model | status = Failed (errText e) }, Cmd.none )

        Hover frac ->
            case ( frac, model.status ) of
                ( Just f, Loaded pts ) ->
                    let
                        t =
                            toFloat model.window.from + f * toFloat (model.window.to - model.window.from)

                        nearest =
                            pts |> List.sortBy (\p -> abs (toFloat p.timestamp - t)) |> List.head
                    in
                    ( { model | hover = nearest }, Cmd.none )

                _ ->
                    ( { model | hover = Nothing }, Cmd.none )


errText : Http.Error -> String
errText e =
    case e of
        Http.BadStatus code ->
            "HTTP " ++ String.fromInt code

        Http.Timeout ->
            "timeout"

        Http.NetworkError ->
            "network error"

        Http.BadBody b_ ->
            b_

        Http.BadUrl u ->
            u



-- View


fmtValue : Float -> String
fmtValue v =
    if abs v >= 100 then
        String.fromInt (round v)

    else if abs v >= 10 then
        Fmt.toFixed 1 v

    else
        Fmt.toFixed 2 v


axisNum : Float -> String
axisNum v =
    if abs v >= 1000 then
        Fmt.toFixed
            (if abs v >= 10000 then
                0

             else
                1
            )
            (v / 1000)
            ++ "k"

    else if abs v >= 10 || v == 0 then
        String.fromInt (round v)

    else
        Fmt.toFixed 1 v


showUnit : Maybe String -> String
showUnit u =
    case u of
        Just "C" ->
            "°C"

        Just s ->
            s

        Nothing ->
            ""


view : Shared -> (String -> String) -> List Metric -> Model -> Html Msg
view shared labelOf metrics model =
    let
        t k =
            Shared.t shared k

        unit =
            metrics |> List.filter (\m -> Just m.key == model.metric) |> List.head |> Maybe.andThen .unit
    in
    case model.metric of
        Nothing ->
            text ""

        Just metric ->
            section [ class "dh", testid "device-history", attribute "data-metric" metric, attribute "data-range" (M.rangeKey model.range) ]
                ([ div [ class "dh-head" ]
                    [ strong [] [ text (t "history.title") ]
                    , select [ class "dh-metric", testid "device-history-metric", value metric, onInput SetMetric, attribute "aria-label" (t "history.metric") ]
                        (List.map
                            (\m ->
                                option [ value m.key, selected (m.key == metric) ]
                                    [ text
                                        (labelOf m.key
                                            ++ (case m.unit of
                                                    Just _ ->
                                                        " (" ++ showUnit m.unit ++ ")"

                                                    Nothing ->
                                                        ""
                                               )
                                        )
                                    ]
                            )
                            metrics
                        )
                    , div [ class "dh-ranges", attribute "role" "radiogroup", attribute "aria-label" (t "history.range") ]
                        (List.map
                            (\r ->
                                button
                                    [ type_ "button"
                                    , attribute "role" "radio"
                                    , attribute "aria-checked"
                                        (if r == model.range then
                                            "true"

                                         else
                                            "false"
                                        )
                                    , class
                                        (if r == model.range then
                                            "is-active"

                                         else
                                            ""
                                        )
                                    , testid ("device-history-range-" ++ M.rangeKey r)
                                    , onClick (SetRange r)
                                    ]
                                    [ text (t ("history.range." ++ M.rangeKey r)) ]
                            )
                            M.ranges
                        )
                    ]
                 ]
                    ++ body shared t unit model
                )


body : Shared -> (String -> String) -> Maybe String -> Model -> List (Html Msg)
body shared t unit model =
    case model.status of
        Loading ->
            [ div [ class "dh-msg", testid "device-history-loading" ] [ text (t "history.loading") ] ]

        Failed e ->
            [ div [ class "dh-msg is-error", testid "device-history-error" ]
                [ text (t "history.error" ++ " — " ++ e)
                , button [ type_ "button", onClick Retry, testid "device-history-retry" ] [ text (t "history.retry") ]
                ]
            ]

        Loaded [] ->
            [ div [ class "dh-msg", testid "device-history-empty" ] [ text (t "history.empty") ] ]

        Loaded pts ->
            let
                signed =
                    M.isSigned pts

                totals =
                    if List.length pts > 1 then
                        M.energyTotals pts unit

                    else
                        Nothing
            in
            [ div
                [ class "dh-chart"
                , testid "device-history-chart"
                , attribute "data-points" (String.fromInt (List.length pts))
                , attribute "data-signed"
                    (if signed then
                        "true"

                     else
                        "false"
                    )
                , style "position" "relative"
                ]
                [ chart shared model pts signed
                , div
                    [ style "position" "absolute"
                    , style "inset" "0"
                    , on "mousemove" hoverDecoder
                    , on "click" hoverDecoder
                    , on "mouseleave" (D.succeed (Hover Nothing))
                    ]
                    []
                , case model.hover of
                    Just h ->
                        tooltip shared t unit signed model h

                    Nothing ->
                        text ""
                ]
            ]
                ++ (case totals of
                        Just tt ->
                            let
                                digits =
                                    if tt.unit == "kWh" then
                                        2

                                    else
                                        1
                            in
                            [ p [ class "dh-totals" ]
                                ([ span [ class "is-in", testid "device-history-in" ] [ text ("+" ++ Fmt.toFixed digits tt.inside ++ " " ++ tt.unit ++ " " ++ t "history.in") ] ]
                                    ++ (if signed || tt.out > 0 then
                                            [ text " · ", span [ class "is-out", testid "device-history-out" ] [ text ("−" ++ Fmt.toFixed digits tt.out ++ " " ++ tt.unit ++ " " ++ t "history.out") ] ]

                                        else
                                            []
                                       )
                                )
                            ]

                        Nothing ->
                            []
                   )


{-| Where the pointer is, as a fraction of the time window (the plot starts after the y axis).
-}
hoverDecoder : D.Decoder Msg
hoverDecoder =
    D.map2
        (\x w ->
            if w <= 0 then
                Hover Nothing

            else
                Hover (Just (clamp 0 1 ((x / w * chartW - padL) / plotW)))
        )
        (D.field "offsetX" D.float)
        (D.at [ "currentTarget", "clientWidth" ] D.float)


chartW : Float
chartW =
    520


chartH : Float
chartH =
    200


padL : Float
padL =
    44


padR : Float
padR =
    8


padT : Float
padT =
    8


padB : Float
padB =
    22


plotW : Float
plotW =
    chartW - padL - padR


chart : Shared -> Model -> List Point -> Bool -> Html Msg
chart shared model pts signed =
    let
        from =
            toFloat model.window.from

        span_ =
            max 1 (toFloat (model.window.to - model.window.from))

        values =
            List.map .value pts

        lo =
            min 0 (List.minimum values |> Maybe.withDefault 0)

        hi =
            max 0 (List.maximum values |> Maybe.withDefault 0)

        ( ymin, ymax ) =
            if hi - lo < 1.0e-9 then
                ( lo - 1, hi + 1 )

            else
                ( lo - (hi - lo) * 0.05, hi + (hi - lo) * 0.05 )

        x ts =
            padL + (toFloat ts - from) / span_ * plotW

        y v =
            padT + (ymax - v) / (ymax - ymin) * (chartH - padT - padB)

        num =
            String.fromFloat

        linePath =
            pts
                |> List.indexedMap
                    (\i p_ ->
                        (if i == 0 then
                            "M"

                         else
                            "L"
                        )
                            ++ num (x p_.timestamp)
                            ++ " "
                            ++ num (y p_.value)
                    )
                |> String.join " "

        area clampV =
            case ( List.head pts, List.reverse pts |> List.head ) of
                ( Just first, Just last ) ->
                    "M"
                        ++ num (x first.timestamp)
                        ++ " "
                        ++ num (y 0)
                        ++ " "
                        ++ String.join " " (List.map (\p_ -> "L" ++ num (x p_.timestamp) ++ " " ++ num (y (clampV p_.value))) pts)
                        ++ " L"
                        ++ num (x last.timestamp)
                        ++ " "
                        ++ num (y 0)
                        ++ " Z"

                _ ->
                    ""

        xTicks =
            List.map (\i -> model.window.from + round (span_ * toFloat i / 6)) (List.range 0 6)

        long =
            model.range == ThreeDays || model.range == Week

        tickLabel ts =
            if long then
                LocalTime.shortDate "en" shared.zone ts

            else
                LocalTime.clockStr shared.zone ts

        yTicks =
            [ hi, 0, lo ] |> List.foldr (\v acc -> if List.member v acc then acc else v :: acc) []
    in
    Svg.svg [ SA.class "recharts-surface", SA.viewBox ("0 0 " ++ num chartW ++ " " ++ num chartH), SA.width "100%", style "display" "block" ]
        (List.concat
            [ List.map
                (\v ->
                    Svg.text_ [ SA.x (num (padL - 4)), SA.y (num (y v + 4)), SA.textAnchor "end", SA.fontSize "11", SA.fill "currentColor", SA.opacity "0.7" ] [ Svg.text (axisNum v) ]
                )
                yTicks
            , List.indexedMap
                (\i ts ->
                    Svg.text_
                        [ SA.x (num (x ts))
                        , SA.y (num (chartH - 6))
                        , SA.textAnchor
                            (if i == 0 then
                                "start"

                             else if i == 6 then
                                "end"

                             else
                                "middle"
                            )
                        , SA.fontSize "11"
                        , SA.fill "currentColor"
                        , SA.opacity "0.7"
                        ]
                        [ Svg.text (tickLabel ts) ]
                )
                xTicks
            , if signed then
                [ Svg.line [ SA.x1 (num padL), SA.x2 (num (chartW - padR)), SA.y1 (num (y 0)), SA.y2 (num (y 0)), SA.stroke "currentColor", SA.strokeOpacity "0.5", SA.strokeDasharray "3 3" ] []
                , Svg.g [ SA.class "dh-area-in" ] [ Svg.path [ SA.class "recharts-area-area", SA.d (area (max 0)), SA.fill "#22c55e", SA.fillOpacity "0.35" ] [] ]
                , Svg.g [ SA.class "dh-area-out" ] [ Svg.path [ SA.class "recharts-area-area", SA.d (area (min 0)), SA.fill "#ef4444", SA.fillOpacity "0.35" ] [] ]
                ]

              else
                []
            , [ Svg.path [ SA.d linePath, SA.fill "none", SA.stroke "#f59e0b", SA.strokeWidth "1.5" ] [] ]
            , case model.hover of
                Just h ->
                    [ Svg.line [ SA.x1 (num (x h.timestamp)), SA.x2 (num (x h.timestamp)), SA.y1 (num padT), SA.y2 (num (chartH - padB)), SA.stroke "currentColor", SA.strokeOpacity "0.4" ] []
                    , Svg.circle [ SA.cx (num (x h.timestamp)), SA.cy (num (y h.value)), SA.r "3.5", SA.fill "#f59e0b" ] []
                    ]

                Nothing ->
                    []
            ]
        )


tooltip : Shared -> (String -> String) -> Maybe String -> Bool -> Model -> Point -> Html Msg
tooltip shared t unit signed model h =
    let
        frac =
            (toFloat (h.timestamp - model.window.from) / toFloat (max 1 (model.window.to - model.window.from)) * plotW + padL) / chartW * 100

        side =
            if frac > 60 then
                [ style "right" (String.fromFloat (100 - frac + 2) ++ "%") ]

            else
                [ style "left" (String.fromFloat (frac + 2) ++ "%") ]
    in
    div ([ class "dh-tip", testid "device-history-tooltip", style "position" "absolute", style "top" "8px", style "pointer-events" "none" ] ++ side)
        ([ div [] [ text (LocalTime.dateStr shared.zone h.timestamp ++ " " ++ LocalTime.clockStr shared.zone h.timestamp) ]
         , b [] [ text (fmtValue h.value ++ " " ++ showUnit unit) ]
         ]
            ++ (if signed && h.value /= 0 then
                    [ span
                        [ class
                            (if h.value > 0 then
                                "is-in"

                             else
                                "is-out"
                            )
                        ]
                        [ text
                            (" · "
                                ++ t
                                    (if h.value > 0 then
                                        "history.charging"

                                     else
                                        "history.discharging"
                                    )
                            )
                        ]
                    ]

                else
                    []
               )
        )
