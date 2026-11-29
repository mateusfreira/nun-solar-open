module Ui.DashboardChart exposing
    ( Click
    , Config
    , RefLine
    , Series
    , XAxis(..)
    , YAxis
    , defaultYAxis
    , monotonePath
    , niceTicks
    , pickTicks
    , textWidth
    , view
    )

{-| Line / area charts drawn in Elm SVG with the same DOM as the original's
Recharts charts (`recharts-responsive-container`, `recharts-surface`,
`recharts-xAxis`, `recharts-line`, `recharts-legend-item`…), so styles and
tests that look for those keep working.
-}

import Html exposing (Html, div, li, span, ul)
import Html.Attributes as HA
import Html.Events
import Json.Decode as D
import Pages.Dashboard.Energy exposing (compactNumber, toFixed)
import Svg exposing (Svg)
import Svg.Attributes as SA


type XAxis
    = Category (List String) -- one label per point; ticks "preserveStartEnd"
    | Numeric { format : Float -> String, ticks : List Float } -- values on a numeric (time) scale


type alias YAxis =
    { id : String
    , right : Bool
    , domain : Maybe ( Float, Float )
    , label : Maybe String
    , stroke : String
    , fontSize : Int
    }


defaultYAxis : YAxis
defaultYAxis =
    { id = "0", right = False, domain = Nothing, label = Nothing, stroke = "var(--text-secondary)", fontSize = 12 }


type alias Series =
    { key : String
    , name : String
    , color : String
    , yAxis : String
    , values : List (Maybe Float)
    , strokeWidth : Float
    , area : Maybe String -- fill (e.g. "url(#forecastGradient)")
    }


type alias RefLine =
    { x : Float, color : String, label : String, testid : String }


type alias Click =
    { index : Int, chartX : Float, chartY : Float }


type alias Config msg =
    { width : Float
    , height : Float
    , narrow : Bool
    , xs : List Float
    , xAxis : XAxis
    , xFontSize : Int
    , yAxes : List YAxis
    , series : List Series
    , legend : Bool
    , refLines : List RefLine
    , defs : List (Svg msg)
    , hover : Maybe Int
    , onHover : Maybe (Maybe Int -> msg)
    , onClick : Maybe (Click -> msg)
    , tooltipLabel : Int -> String
    , tooltipValue : Series -> Float -> String
    }


type alias Box =
    { left : Float, top : Float, width : Float, height : Float }



-- TICKS


{-| Recharts' "nice" tick values (tickCount 5) for a domain.
-}
niceTicks : Int -> ( Float, Float ) -> List Float
niceTicks count ( lo0, hi0 ) =
    let
        ( lo, hi ) =
            if hi0 < lo0 then
                ( hi0, lo0 )

            else
                ( lo0, hi0 )
    in
    if hi == lo then
        if lo == 0 then
            List.range 0 (count - 1) |> List.map toFloat

        else
            let
                step =
                    niceStep (abs lo / toFloat (count - 1)) 0
            in
            List.range 0 (count - 1) |> List.map (\i -> lo - step * toFloat (count // 2) + step * toFloat i)

    else
        let
            go correction =
                let
                    step =
                        niceStep ((hi - lo) / toFloat (count - 1)) correction

                    start =
                        toFloat (floor (lo / step + 1.0e-9)) * step

                    end =
                        toFloat (ceiling (hi / step - 1.0e-9)) * step

                    n =
                        round ((end - start) / step) + 1
                in
                if n > count && correction < 10 then
                    go (correction + 1)

                else
                    List.range 0 (n - 1) |> List.map (\i -> clean (start + step * toFloat i))
        in
        go 0


clean : Float -> Float
clean x =
    toFloat (round (x * 1.0e6)) / 1.0e6


niceStep : Float -> Int -> Float
niceStep rough correction =
    if rough <= 0 then
        1

    else
        let
            digitCount =
                floor (logBase 10 rough) + 1

            digitValue =
                10 ^ toFloat digitCount

            ratio =
                rough / digitValue

            scale =
                if digitCount /= 1 then
                    0.05

                else
                    0.1

            amended =
                toFloat (ceiling (ratio / scale - 1.0e-9) + correction) * scale
        in
        amended * digitValue


{-| Rough rendered width of a tick label (system UI font).
-}
textWidth : Int -> String -> Float
textWidth fontSize s =
    toFloat (String.length s) * toFloat fontSize * 0.62


{-| Which category ticks to draw: first and last always, the rest only when
they do not collide ("preserveStartEnd" with a minimum gap). Returns
(index, label centre x).
-}
pickTicks : { gap : Float, fontSize : Int, start : Float, end : Float } -> List ( Int, Float, String ) -> List ( Int, Float, String )
pickTicks o ticks =
    let
        clampC x w =
            max (o.start + w / 2) (min (o.end - w / 2) x)

        placed =
            List.map (\( i, x, l ) -> ( i, clampC x (textWidth o.fontSize l), l )) ticks
    in
    case ( List.head placed, List.head (List.reverse placed) ) of
        ( Just first, Just last ) ->
            if List.length placed <= 1 then
                placed

            else
                let
                    ( _, lastX, lastL ) =
                        last

                    lastStart =
                        lastX - textWidth o.fontSize lastL / 2

                    ( _, firstX, firstL ) =
                        first

                    step ( i, x, l ) ( prevEnd, acc ) =
                        let
                            w =
                                textWidth o.fontSize l
                        in
                        if x - w / 2 >= prevEnd + o.gap && x + w / 2 <= lastStart - o.gap then
                            ( x + w / 2, ( i, x, l ) :: acc )

                        else
                            ( prevEnd, acc )

                    ( _, middle ) =
                        List.foldl step ( firstX + textWidth o.fontSize firstL / 2, [] ) (List.drop 1 placed |> List.take (List.length placed - 2))

                    firstEnd =
                        firstX + textWidth o.fontSize firstL / 2
                in
                if lastStart < firstEnd + o.gap then
                    [ first ]

                else
                    first :: List.reverse middle ++ [ last ]

        _ ->
            []



-- PATHS


fmt : Float -> String
fmt x =
    String.fromFloat (toFloat (round (x * 100)) / 100)


{-| d3 `curveMonotoneX` through the points (one segment).
-}
monotonePath : List ( Float, Float ) -> String
monotonePath pts =
    case pts of
        [] ->
            ""

        [ ( x, y ) ] ->
            "M" ++ fmt x ++ "," ++ fmt y

        [ ( x0, y0 ), ( x1, y1 ) ] ->
            "M" ++ fmt x0 ++ "," ++ fmt y0 ++ "L" ++ fmt x1 ++ "," ++ fmt y1

        ( x0, y0 ) :: _ ->
            let
                arr =
                    pts

                sign v =
                    if v > 0 then
                        1

                    else if v < 0 then
                        -1

                    else
                        0

                slope3 ( xa, ya ) ( xb, yb ) ( xc, yc ) =
                    let
                        h0 =
                            xb - xa

                        h1 =
                            xc - xb

                        s0 =
                            if h0 == 0 then
                                0

                            else
                                (yb - ya) / h0

                        s1 =
                            if h1 == 0 then
                                0

                            else
                                (yc - yb) / h1

                        p =
                            if h0 + h1 == 0 then
                                0

                            else
                                (s0 * h1 + s1 * h0) / (h0 + h1)

                        r =
                            (sign s0 + sign s1) * List.foldl min (abs s0) [ abs s1, 0.5 * abs p ]
                    in
                    if isNaN r then
                        0

                    else
                        r

                slope2 ( xa, ya ) ( xb, yb ) t =
                    let
                        h =
                            xb - xa
                    in
                    if h == 0 then
                        t

                    else
                        (3 * (yb - ya) / h - t) / 2

                triples =
                    List.map3 (\a b c -> slope3 a b c) arr (List.drop 1 arr) (List.drop 2 arr)

                interior =
                    triples

                firstT =
                    case ( arr, interior ) of
                        ( a :: b :: _, t1 :: _ ) ->
                            slope2 a b t1

                        _ ->
                            0

                lastT =
                    case ( List.reverse arr, List.reverse interior ) of
                        ( z :: y :: _, tl :: _ ) ->
                            slope2 y z tl

                        _ ->
                            0

                tangents =
                    firstT :: interior ++ [ lastT ]

                segs =
                    List.map4
                        (\( xa, ya ) ( xb, yb ) ta tb ->
                            let
                                dx =
                                    (xb - xa) / 3
                            in
                            "C" ++ fmt (xa + dx) ++ "," ++ fmt (ya + dx * ta) ++ "," ++ fmt (xb - dx) ++ "," ++ fmt (yb - dx * tb) ++ "," ++ fmt xb ++ "," ++ fmt yb
                        )
                        arr
                        (List.drop 1 arr)
                        tangents
                        (List.drop 1 tangents)
            in
            "M" ++ fmt x0 ++ "," ++ fmt y0 ++ String.concat segs


{-| Splits a series at missing values (Recharts does not connect nulls).
-}
segments : List ( Float, Maybe Float ) -> List (List ( Float, Float ))
segments pts =
    let
        step ( x, my ) ( cur, acc ) =
            case my of
                Just y ->
                    ( ( x, y ) :: cur, acc )

                Nothing ->
                    if List.isEmpty cur then
                        ( cur, acc )

                    else
                        ( [], List.reverse cur :: acc )

        ( last, done ) =
            List.foldl step ( [], [] ) pts
    in
    List.reverse
        (if List.isEmpty last then
            done

         else
            List.reverse last :: done
        )



-- VIEW


yAxisWidth : Bool -> Float
yAxisWidth narrow =
    if narrow then
        34

    else
        60


domainOf : Config msg -> YAxis -> ( Float, Float )
domainOf cfg axis =
    case axis.domain of
        Just d ->
            d

        Nothing ->
            let
                vals =
                    cfg.series |> List.filter (\s -> s.yAxis == axis.id) |> List.concatMap (\s -> List.filterMap identity s.values)

                hi =
                    List.maximum vals |> Maybe.withDefault 0

                lo =
                    List.minimum vals |> Maybe.withDefault 0
            in
            ( min 0 lo, max 0 hi )


view : Config msg -> Html msg
view cfg =
    let
        w =
            max 120 cfg.width

        h =
            cfg.height

        margin =
            if cfg.narrow then
                { top = 6, right = 2, bottom = 0, left = 0 }

            else
                { top = 5, right = 5, bottom = 5, left = 5 }

        legendH =
            if cfg.legend then
                if cfg.narrow then
                    20

                else
                    26

            else
                0

        xAxisH =
            30

        leftAxes =
            List.filter (not << .right) cfg.yAxes

        rightAxes =
            List.filter .right cfg.yAxes

        aw =
            yAxisWidth cfg.narrow

        box =
            { left = margin.left + aw * toFloat (List.length leftAxes)
            , top = margin.top
            , width = w - margin.left - margin.right - aw * toFloat (List.length leftAxes + List.length rightAxes)
            , height = h - margin.top - margin.bottom - xAxisH - legendH
            }

        n =
            List.length cfg.xs

        ( xMin, xMax ) =
            case cfg.xAxis of
                Category _ ->
                    ( 0, toFloat (max 1 (n - 1)) )

                Numeric _ ->
                    let
                        all =
                            cfg.xs ++ List.map .x cfg.refLines
                    in
                    ( List.minimum all |> Maybe.withDefault 0, List.maximum all |> Maybe.withDefault 1 )

        xPos x =
            if xMax == xMin then
                box.left + box.width / 2

            else
                box.left + (x - xMin) / (xMax - xMin) * box.width

        xOfIndex i x =
            case cfg.xAxis of
                Category _ ->
                    xPos (toFloat i)

                Numeric _ ->
                    xPos x

        axisScale axis =
            let
                ticks =
                    niceTicks 5 (domainOf cfg axis)

                lo =
                    List.minimum ticks |> Maybe.withDefault 0

                hi =
                    List.maximum ticks |> Maybe.withDefault 1
            in
            ( ticks
            , \v ->
                if hi == lo then
                    box.top + box.height

                else
                    box.top + box.height - (v - lo) / (hi - lo) * box.height
            )

        scales =
            List.map (\a -> ( a.id, axisScale a )) cfg.yAxes

        scaleFor id =
            scales |> List.filter (\( i, _ ) -> i == id) |> List.head |> Maybe.map (Tuple.second >> Tuple.second) |> Maybe.withDefault (\_ -> box.top + box.height)

        gridYs =
            case List.head scales of
                Just ( _, ( ticks, sc ) ) ->
                    List.map sc ticks

                Nothing ->
                    []

        xTickSize =
            if cfg.narrow then
                4

            else
                6

        xTickMargin =
            if cfg.narrow then
                4

            else
                2

        xFont =
            if cfg.narrow then
                10

            else
                cfg.xFontSize

        xTicks =
            let
                gap =
                    if cfg.narrow then
                        28

                    else
                        5

                o =
                    { gap = gap, fontSize = xFont, start = box.left, end = box.left + box.width }
            in
            case cfg.xAxis of
                Category labels ->
                    pickTicks o (List.indexedMap (\i l -> ( i, xPos (toFloat i), l )) labels)

                Numeric nm ->
                    nm.ticks
                        |> List.filter (\t -> t >= xMin && t <= xMax)
                        |> List.indexedMap (\i t -> ( i, xPos t, nm.format t ))
                        |> pickTicks o

        gridXs =
            List.map (\( _, x, _ ) -> x) xTicks

        grid =
            Svg.g [ SA.class "recharts-cartesian-grid" ]
                [ Svg.g [ SA.class "recharts-cartesian-grid-horizontal" ]
                    (List.map
                        (\y -> Svg.line [ SA.stroke "var(--border)", SA.strokeDasharray "3 3", SA.fill "none", SA.x1 (fmt box.left), SA.y1 (fmt y), SA.x2 (fmt (box.left + box.width)), SA.y2 (fmt y) ] [])
                        gridYs
                    )
                , Svg.g [ SA.class "recharts-cartesian-grid-vertical" ]
                    (List.map
                        (\x -> Svg.line [ SA.stroke "var(--border)", SA.strokeDasharray "3 3", SA.fill "none", SA.x1 (fmt x), SA.y1 (fmt box.top), SA.x2 (fmt x), SA.y2 (fmt (box.top + box.height)) ] [])
                        gridXs
                    )
                ]

        axisY =
            box.top + box.height

        xAxisView =
            Svg.g [ SA.class "recharts-layer recharts-cartesian-axis recharts-xAxis xAxis" ]
                [ Svg.line [ SA.class "recharts-cartesian-axis-line", SA.stroke "var(--text-secondary)", SA.fill "none", SA.x1 (fmt box.left), SA.y1 (fmt axisY), SA.x2 (fmt (box.left + box.width)), SA.y2 (fmt axisY) ] []
                , Svg.g [ SA.class "recharts-cartesian-axis-ticks" ]
                    (List.map
                        (\( _, x, l ) ->
                            Svg.g [ SA.class "recharts-layer recharts-cartesian-axis-tick" ]
                                [ Svg.line [ SA.class "recharts-cartesian-axis-tick-line", SA.stroke "var(--text-secondary)", SA.fill "none", SA.x1 (fmt x), SA.y1 (fmt axisY), SA.x2 (fmt x), SA.y2 (fmt (axisY + xTickSize)) ] []
                                , Svg.text_
                                    [ SA.class "recharts-text recharts-cartesian-axis-tick-value"
                                    , SA.x (fmt x)
                                    , SA.y (fmt (axisY + xTickSize + xTickMargin))
                                    , SA.textAnchor "middle"
                                    , SA.fill "var(--text-secondary)"
                                    , SA.fontSize (String.fromInt xFont)
                                    , SA.dy "0.71em"
                                    ]
                                    [ Svg.tspan [] [ Svg.text l ] ]
                                ]
                        )
                        xTicks
                    )
                ]

        yAxisView idx axis =
            let
                ( ticks, sc ) =
                    axisScale axis

                sameSide =
                    List.filter (\a -> a.right == axis.right) cfg.yAxes

                pos =
                    List.length (List.filter (\a -> a.right == axis.right) (List.take idx cfg.yAxes))

                ax =
                    if axis.right then
                        box.left + box.width + aw * toFloat pos

                    else
                        box.left - aw * toFloat pos

                tickSize =
                    if cfg.narrow then
                        3

                    else
                        6

                tickMargin =
                    2

                font =
                    if cfg.narrow then
                        10

                    else
                        axis.fontSize

                dir =
                    if axis.right then
                        1

                    else
                        -1

                label v =
                    if cfg.narrow then
                        compactNumber v

                    else
                        String.fromFloat v

                _ =
                    sameSide
            in
            Svg.g [ SA.class "recharts-layer recharts-cartesian-axis recharts-yAxis yAxis" ]
                ([ Svg.line [ SA.class "recharts-cartesian-axis-line", SA.stroke axis.stroke, SA.fill "none", SA.x1 (fmt ax), SA.y1 (fmt box.top), SA.x2 (fmt ax), SA.y2 (fmt (box.top + box.height)) ] []
                 , Svg.g [ SA.class "recharts-cartesian-axis-ticks" ]
                    (List.map
                        (\t ->
                            let
                                y =
                                    sc t
                            in
                            Svg.g [ SA.class "recharts-layer recharts-cartesian-axis-tick" ]
                                [ Svg.line [ SA.class "recharts-cartesian-axis-tick-line", SA.stroke axis.stroke, SA.fill "none", SA.x1 (fmt ax), SA.y1 (fmt y), SA.x2 (fmt (ax + dir * tickSize)), SA.y2 (fmt y) ] []
                                , Svg.text_
                                    [ SA.class "recharts-text recharts-cartesian-axis-tick-value"
                                    , SA.x (fmt (ax + dir * (tickSize + tickMargin)))
                                    , SA.y (fmt y)
                                    , SA.textAnchor
                                        (if axis.right then
                                            "start"

                                         else
                                            "end"
                                        )
                                    , SA.fill axis.stroke
                                    , SA.fontSize (String.fromInt font)
                                    , SA.dy "0.355em"
                                    ]
                                    [ Svg.tspan [] [ Svg.text (label t) ] ]
                                ]
                        )
                        ticks
                    )
                 ]
                    ++ (case ( cfg.narrow, axis.label ) of
                            ( False, Just l ) ->
                                [ Svg.text_
                                    [ SA.class "recharts-text recharts-label"
                                    , SA.x
                                        (fmt
                                            (if axis.right then
                                                ax + aw - 5

                                             else
                                                ax - aw + 5
                                            )
                                        )
                                    , SA.y (fmt (box.top + box.height / 2))
                                    , SA.textAnchor
                                        (if axis.right then
                                            "end"

                                         else
                                            "start"
                                        )
                                    , SA.fill axis.stroke
                                    , SA.dy "0.355em"
                                    ]
                                    [ Svg.tspan [] [ Svg.text l ] ]
                                ]

                            _ ->
                                []
                       )
                )

        seriesView s =
            let
                sc =
                    scaleFor s.yAxis

                pts =
                    List.map3 (\i x mv -> ( xOfIndex i x, Maybe.map sc mv )) (List.range 0 (n - 1)) cfg.xs s.values

                segs =
                    segments pts

                baseline =
                    box.top + box.height
            in
            case s.area of
                Just fill ->
                    Svg.g [ SA.class "recharts-layer recharts-area" ]
                        (List.concatMap
                            (\seg ->
                                case ( List.head seg, List.head (List.reverse seg) ) of
                                    ( Just ( fx, _ ), Just ( lx, _ ) ) ->
                                        [ Svg.path [ SA.class "recharts-curve recharts-area-area", SA.d (monotonePath seg ++ "L" ++ fmt lx ++ "," ++ fmt baseline ++ "L" ++ fmt fx ++ "," ++ fmt baseline ++ "Z"), SA.fill fill, SA.stroke "none" ] []
                                        , Svg.path [ SA.class "recharts-curve recharts-area-curve", SA.d (monotonePath seg), SA.stroke s.color, SA.strokeWidth (String.fromFloat s.strokeWidth), SA.fill "none" ] []
                                        ]

                                    _ ->
                                        []
                            )
                            segs
                        )

                Nothing ->
                    Svg.g [ SA.class "recharts-layer recharts-line" ]
                        (List.map
                            (\seg -> Svg.path [ SA.class "recharts-curve recharts-line-curve", SA.d (monotonePath seg), SA.stroke s.color, SA.strokeWidth (String.fromFloat s.strokeWidth), SA.fill "none" ] [])
                            segs
                        )

        refView r =
            let
                x =
                    xPos r.x
            in
            Svg.g [ SA.class "recharts-layer recharts-reference-line" ]
                [ Svg.line [ SA.class "recharts-reference-line-line", SA.stroke r.color, SA.strokeWidth "1.5", SA.fill "none", SA.x1 (fmt x), SA.y1 (fmt box.top), SA.x2 (fmt x), SA.y2 (fmt (box.top + box.height)) ] []
                , Svg.text_
                    [ SA.x (fmt x)
                    , SA.y (fmt (box.top + 12))
                    , SA.fill r.color
                    , SA.fontSize "10"
                    , SA.fontWeight "700"
                    , SA.textAnchor "middle"
                    , HA.attribute "data-testid" r.testid
                    ]
                    [ Svg.text r.label ]
                ]

        nearestIndex px =
            if n == 0 then
                Nothing

            else
                List.map2 (\i x -> ( i, abs (xOfIndex i x - px) )) (List.range 0 (n - 1)) cfg.xs
                    |> List.sortBy Tuple.second
                    |> List.head
                    |> Maybe.map Tuple.first

        -- offsetX/Y are relative to the overlay rect, which covers the whole surface.
        pointer toMsg =
            D.map3
                (\ox oy cw ->
                    let
                        k =
                            if cw > 0 then
                                w / cw

                            else
                                1
                    in
                    toMsg (ox * k) (oy * k)
                )
                (D.field "offsetX" D.float)
                (D.field "offsetY" D.float)
                (D.oneOf [ D.at [ "currentTarget", "clientWidth" ] D.float, D.succeed 0 ])

        inPlot x y =
            x >= box.left && x <= box.left + box.width && y >= box.top && y <= box.top + box.height

        events =
            List.filterMap identity
                [ cfg.onClick
                    |> Maybe.map
                        (\toMsg ->
                            Html.Events.on "click"
                                (pointer (\x y -> ( x, y ))
                                    |> D.andThen
                                        (\( x, y ) ->
                                            case ( inPlot x y, nearestIndex x ) of
                                                ( True, Just i ) ->
                                                    D.succeed (toMsg { index = i, chartX = x, chartY = y })

                                                _ ->
                                                    D.fail "outside"
                                        )
                                )
                        )
                , cfg.onHover
                    |> Maybe.map
                        (\toMsg ->
                            Html.Events.on "mousemove"
                                (pointer
                                    (\x y ->
                                        if inPlot x y then
                                            toMsg (nearestIndex x)

                                        else
                                            toMsg Nothing
                                    )
                                )
                        )
                , cfg.onHover |> Maybe.map (\toMsg -> Html.Events.on "mouseleave" (D.succeed (toMsg Nothing)))
                ]

        hoverX =
            cfg.hover
                |> Maybe.andThen
                    (\i ->
                        List.drop i cfg.xs |> List.head |> Maybe.map (\x -> ( i, xOfIndex i x ))
                    )

        cursor =
            case hoverX of
                Just ( _, x ) ->
                    [ Svg.path [ SA.class "recharts-curve recharts-tooltip-cursor", SA.stroke "#ccc", SA.fill "none", SA.d ("M" ++ fmt x ++ "," ++ fmt box.top ++ "L" ++ fmt x ++ "," ++ fmt (box.top + box.height)) ] [] ]

                Nothing ->
                    []

        tooltip =
            case hoverX of
                Just ( i, x ) ->
                    let
                        rows =
                            cfg.series
                                |> List.filterMap (\s -> List.drop i s.values |> List.head |> Maybe.andThen identity |> Maybe.map (\val -> ( s, val )))

                        tipW =
                            170

                        left =
                            if x + 10 + tipW > w then
                                max 0 (x - 10 - tipW)

                            else
                                x + 10
                    in
                    [ div
                        [ HA.class "recharts-tooltip-wrapper"
                        , HA.style "position" "absolute"
                        , HA.style "top" "0"
                        , HA.style "left" "0"
                        , HA.style "pointer-events" "none"
                        , HA.style "transform" ("translate(" ++ fmt left ++ "px, " ++ fmt (box.top + 10) ++ "px)")
                        , HA.style "z-index" "10"
                        ]
                        [ div
                            [ HA.class "recharts-default-tooltip"
                            , HA.style "margin" "0"
                            , HA.style "padding" "10px"
                            , HA.style "background" "var(--bg-secondary)"
                            , HA.style "border" "1px solid var(--border)"
                            , HA.style "border-radius" "8px"
                            , HA.style "white-space" "nowrap"
                            ]
                            [ Html.p [ HA.class "recharts-tooltip-label", HA.style "margin" "0", HA.style "color" "var(--text-primary)" ] [ Html.text (cfg.tooltipLabel i) ]
                            , ul [ HA.class "recharts-tooltip-item-list", HA.style "padding" "0", HA.style "margin" "0" ]
                                (List.map
                                    (\( s, val ) ->
                                        li [ HA.class "recharts-tooltip-item", HA.style "display" "block", HA.style "padding-top" "4px", HA.style "color" s.color ]
                                            [ span [ HA.class "recharts-tooltip-item-name" ] [ Html.text s.name ]
                                            , span [ HA.class "recharts-tooltip-item-separator" ] [ Html.text " : " ]
                                            , span [ HA.class "recharts-tooltip-item-value" ] [ Html.text (cfg.tooltipValue s val) ]
                                            ]
                                    )
                                    rows
                                )
                            ]
                        ]
                    ]

                Nothing ->
                    []

        legend =
            if cfg.legend then
                [ div
                    [ HA.class "recharts-legend-wrapper"
                    , HA.style "position" "absolute"
                    , HA.style "width" (fmt (w - margin.left - margin.right) ++ "px")
                    , HA.style "height" "auto"
                    , HA.style "left" (fmt margin.left ++ "px")
                    , HA.style "bottom" (fmt margin.bottom ++ "px")
                    ]
                    [ ul
                        [ HA.class "recharts-default-legend"
                        , HA.style "padding" "0"
                        , HA.style "margin" "0"
                        , HA.style "text-align" "center"
                        , HA.style "font-size"
                            (if cfg.narrow then
                                "11px"

                             else
                                "inherit"
                            )
                        , HA.style "line-height"
                            (if cfg.narrow then
                                "16px"

                             else
                                "normal"
                            )
                        ]
                        (List.indexedMap
                            (\i s ->
                                let
                                    icon =
                                        if cfg.narrow then
                                            8

                                        else
                                            14
                                in
                                li
                                    [ HA.class ("recharts-legend-item legend-item-" ++ String.fromInt i)
                                    , HA.style "display" "inline-block"
                                    , HA.style "margin-right" "10px"
                                    ]
                                    [ Svg.svg
                                        [ SA.class "recharts-surface"
                                        , SA.width (String.fromInt icon)
                                        , SA.height (String.fromInt icon)
                                        , SA.viewBox "0 0 32 32"
                                        , HA.style "display" "inline-block"
                                        , HA.style "vertical-align" "middle"
                                        , HA.style "margin-right" "4px"
                                        ]
                                        [ Svg.path [ SA.strokeWidth "4", SA.fill "none", SA.stroke s.color, SA.d "M0,16h10.666666666666666A5.333333333333333,5.333333333333333,0,1,1,21.333333333333332,16H32M21.333333333333332,16A5.333333333333333,5.333333333333333,0,1,1,10.666666666666666,16", SA.class "recharts-legend-icon" ] [] ]
                                    , span [ HA.class "recharts-legend-item-text", HA.style "color" s.color ] [ Html.text s.name ]
                                    ]
                            )
                            cfg.series
                        )
                    ]
                ]

            else
                []
    in
    div
        [ HA.class "recharts-responsive-container"
        , HA.style "width" "100%"
        , HA.style "height" (fmt h ++ "px")
        , HA.style "min-width" "0"
        ]
        [ div
            [ HA.class "recharts-wrapper"
            , HA.style "position" "relative"
            , HA.style "cursor"
                (if cfg.onClick /= Nothing then
                    "pointer"

                 else
                    "default"
                )
            , HA.style "width" "100%"
            , HA.style "height" (fmt h ++ "px")
            ]
            ([ Svg.svg
                ([ SA.class "recharts-surface"
                 , SA.viewBox ("0 0 " ++ fmt w ++ " " ++ fmt h)
                 , SA.width "100%"
                 , SA.height (fmt h)
                 , SA.preserveAspectRatio "none"
                 , HA.style "display" "block"
                 ]
                    ++ events
                )
                (Svg.defs [] cfg.defs
                    :: grid
                    :: xAxisView
                    :: List.indexedMap yAxisView cfg.yAxes
                    ++ List.map seriesView cfg.series
                    ++ List.map refView cfg.refLines
                    ++ cursor
                    ++ [ Svg.rect [ SA.x "0", SA.y "0", SA.width (fmt w), SA.height (fmt h), SA.fill "transparent", HA.style "pointer-events" "all" ] [] ]
                )
             ]
                ++ tooltip
                ++ legend
            )
        ]
