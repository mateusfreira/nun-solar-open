module Pages.Payback exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| /payback: what the counted equipment cost, what the house has saved since
(its consumption × the electricity price: off-grid, every kWh used is one not
bought), and which device is paid, in order. Range filter for the savings of a
period (React components/payback/PaybackPage.tsx).
-}

import Api
import Html exposing (Html, b, button, div, h2, h3, header, i, li, ol, p, section, small, span, text, ul)
import Html.Attributes exposing (attribute, class, classList, disabled, style, type_, value)
import Html.Events exposing (onClick, onInput)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Payback.Fmt as Fmt exposing (RangeKey(..))
import Shared exposing (Effect(..), Event, Shared, testid)
import Svg
import Svg.Attributes as SA
import Task exposing (Task)
import Time
import Ui.DeviceActions as DA
import Url


type alias Item =
    { deviceId : String
    , name : String
    , kind : String
    , price : Float
    , purchaseDate : String
    , paid : Float
    , remaining : Float
    , pct : Float
    , paidOffDate : Maybe String
    , forecastDate : Maybe String
    }


type alias Other =
    { deviceId : String, name : String, kind : String }


type alias Totals =
    { investment : Float
    , saved : Float
    , remaining : Float
    , pct : Float
    , countingSince : Maybe String
    , paidOffDate : Maybe String
    , forecastDate : Maybe String
    }


type alias Day =
    { date : String, kwh : Float, value : Float }


type alias Data =
    { currency : String
    , pricePerKwh : Float
    , firstDay : Maybe String
    , items : List Item
    , notCounted : List Other
    , totals : Totals
    , rangeKwh : Float
    , rangeSaved : Float
    , missingDays : Int
    , perDay : List Day
    , savedPerDay : Float
    }


type alias Model =
    { today : String -- where the browser is; "" until the clock answers
    , range : RangeKey
    , from : String -- the custom period
    , to : String
    , data : Maybe Data
    , error : Maybe String
    , busy : Maybe String
    }


type Msg
    = GotToday String
    | SetRange RangeKey
    | SetFrom String
    | SetTo String
    | Loaded String (Result Http.Error Data)
    | Retry
    | Move Int Int
    | Moved (Result Http.Error ())
    | EditDevice String



-- DECODING


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


num : String -> D.Decoder Float
num k =
    D.oneOf [ D.field k D.float, D.succeed 0 ]


date : String -> D.Decoder (Maybe String)
date k =
    D.oneOf [ D.field k (D.nullable D.string), D.succeed Nothing ]


str : String -> D.Decoder String
str k =
    D.oneOf [ D.field k D.string, D.succeed "" ]


itemDecoder : D.Decoder Item
itemDecoder =
    D.succeed Item
        |> andMap (D.field "deviceId" D.string)
        |> andMap (str "name")
        |> andMap (str "type")
        |> andMap (num "price")
        |> andMap (str "purchaseDate")
        |> andMap (num "paid")
        |> andMap (num "remaining")
        |> andMap (num "pct")
        |> andMap (date "paidOffDate")
        |> andMap (date "forecastDate")


dataDecoder : D.Decoder Data
dataDecoder =
    D.succeed Data
        |> andMap (D.oneOf [ D.field "currency" D.string, D.succeed "R$" ])
        |> andMap (num "pricePerKwh")
        |> andMap (D.oneOf [ D.at [ "source", "firstDay" ] (D.nullable D.string), D.succeed Nothing ])
        |> andMap (D.oneOf [ D.field "items" (D.list itemDecoder), D.succeed [] ])
        |> andMap (D.oneOf [ D.field "notCounted" (D.list (D.map3 Other (D.field "deviceId" D.string) (str "name") (str "type"))), D.succeed [] ])
        |> andMap
            (D.field "totals"
                (D.succeed Totals
                    |> andMap (num "investment")
                    |> andMap (num "saved")
                    |> andMap (num "remaining")
                    |> andMap (num "pct")
                    |> andMap (date "countingSince")
                    |> andMap (date "paidOffDate")
                    |> andMap (date "forecastDate")
                )
            )
        |> andMap (D.oneOf [ D.at [ "range", "kwh" ] D.float, D.succeed 0 ])
        |> andMap (D.oneOf [ D.at [ "range", "saved" ] D.float, D.succeed 0 ])
        |> andMap (D.oneOf [ D.at [ "range", "missingDays" ] D.int, D.succeed 0 ])
        |> andMap (D.oneOf [ D.at [ "range", "perDay" ] (D.list (D.map3 Day (D.field "date" D.string) (num "kwh") (num "value"))), D.succeed [] ])
        |> andMap (D.oneOf [ D.at [ "pace30", "savedPerDay" ] D.float, D.succeed 0 ])



-- UPDATE


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { today = "", range = D30, from = "", to = "", data = Nothing, error = Nothing, busy = Nothing }
    , Task.perform GotToday (Task.map2 Fmt.localDate Time.here Time.now)
    )


{-| The address of the period on screen; answers for another one are dropped.
-}
currentQuery : Model -> String
currentQuery model =
    Fmt.query (Fmt.rangeWindow model.range model.today ( model.from, model.to ))


load : Model -> ( Model, Cmd Msg, List Effect )
load model =
    let
        url =
            currentQuery model
    in
    ( { model | error = Nothing }, Api.getJson url dataDecoder (Loaded url), [] )


{-| PATCH /api/devices/:id/payback: the order number of one counted device.
-}
setOrder : Item -> Int -> Task Http.Error ()
setOrder item order =
    Http.task
        { method = "PATCH"
        , headers = []
        , url = "/api/devices/" ++ Url.percentEncode item.deviceId ++ "/payback"
        , body =
            Http.jsonBody
                (E.object
                    [ ( "enabled", E.bool True )
                    , ( "price", E.float item.price )
                    , ( "purchaseDate", E.string item.purchaseDate )
                    , ( "order", E.int order )
                    ]
                )
        , resolver =
            Http.stringResolver
                (\resp ->
                    case resp of
                        Http.GoodStatus_ _ _ ->
                            Ok ()

                        Http.BadStatus_ meta body ->
                            case D.decodeString (D.field "error" D.string) body of
                                Ok m ->
                                    Err (Http.BadBody m)

                                Err _ ->
                                    Err (Http.BadStatus meta.statusCode)

                        Http.Timeout_ ->
                            Err Http.Timeout

                        Http.NetworkError_ ->
                            Err Http.NetworkError

                        Http.BadUrl_ u ->
                            Err (Http.BadUrl u)
                )
        , timeout = Just 30000
        }


nth : Int -> List a -> Maybe a
nth n list =
    if n < 0 then
        Nothing

    else
        List.head (List.drop n list)


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update _ msg model =
    case msg of
        GotToday today ->
            load { model | today = today, from = Fmt.daysBefore 29 today, to = today }

        SetRange r ->
            load { model | range = r }

        SetFrom v ->
            if v == "" then
                ( model, Cmd.none, [] )

            else
                load { model | from = v }

        SetTo v ->
            if v == "" then
                ( model, Cmd.none, [] )

            else
                load { model | to = v }

        Loaded url result ->
            if url /= currentQuery model then
                ( model, Cmd.none, [] )

            else
                case result of
                    Ok data ->
                        ( { model | data = Just data }, Cmd.none, [] )

                    Err e ->
                        ( { model | error = Just (Api.errorMessage e) }, Cmd.none, [] )

        Retry ->
            load model

        -- ↑/↓: the two neighbours swap places. Positions in the list are sent, so equal order numbers still swap.
        Move index dir ->
            let
                items =
                    model.data |> Maybe.map .items |> Maybe.withDefault []
            in
            case ( nth index items, nth (index + dir) items ) of
                ( Just a, Just other ) ->
                    ( { model | busy = Just a.deviceId }
                    , setOrder a (index + dir + 1) |> Task.andThen (\_ -> setOrder other (index + 1)) |> Task.attempt Moved
                    , []
                    )

                _ ->
                    ( model, Cmd.none, [] )

        Moved (Ok ()) ->
            load { model | busy = Nothing }

        Moved (Err e) ->
            ( { model | busy = Nothing, error = Just (Api.errorMessage e) }, Cmd.none, [] )

        EditDevice id ->
            ( model, Cmd.none, [ NavigateTo ("/devices?edit=" ++ Url.percentEncode id) ] )


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.none



-- VIEW


view : Shared -> Model -> Html Msg
view shared model =
    let
        t k =
            Shared.t shared ("payback." ++ k)
    in
    case ( model.data, model.error ) of
        ( Nothing, Just err ) ->
            div [ class "pb-page", testid "payback-page" ]
                [ h2 [] [ text (t "title") ]
                , p [ class "pb-error", testid "payback-error" ]
                    [ text (t "error" ++ " — " ++ err ++ " "), button [ onClick Retry ] [ text (t "retry") ] ]
                ]

        ( Nothing, Nothing ) ->
            div [ class "loading", testid "payback-loading" ] [ text (t "loading") ]

        ( Just data, _ ) ->
            viewData shared model data


viewData : Shared -> Model -> Data -> Html Msg
viewData shared model data =
    let
        t k =
            Shared.t shared ("payback." ++ k)

        tv k vars =
            Shared.tv shared ("payback." ++ k) vars

        money =
            Fmt.money data.currency

        day =
            Fmt.fmtDate shared.i18n.locale

        totals =
            data.totals

        pct v =
            String.fromInt (round v)

        bar v =
            div [ class "pb-bar", attribute "aria-label" (pct v ++ "%") ] [ i [ style "width" (String.fromFloat (clamp 0 100 v) ++ "%") ] [] ]

        card extra label big rest =
            div [ classList [ ( "pb-card", True ), ( "is-good", extra ) ] ] (span [] [ text label ] :: big :: rest)

        days =
            List.length data.perDay

        count =
            List.length data.items
    in
    div [ class "pb-page", testid "payback-page" ]
        [ header [ class "pb-head" ]
            [ h2 [] [ text ("💰 " ++ t "title") ]
            , p [ class "pb-method", testid "payback-method" ]
                [ text (tv "method" [ ( "price", money data.pricePerKwh ), ( "since", day data.firstDay ) ]) ]
            ]
        , section [ class "pb-cards" ]
            [ card False
                (t "investment")
                (b [ testid "payback-investment" ] [ text (money totals.investment) ])
                [ small [] [ text (tv "devicesCounted" [ ( "n", String.fromInt count ) ]) ] ]
            , card True
                (t "saved")
                (b [ testid "payback-saved" ] [ text (money totals.saved) ])
                [ small []
                    [ text
                        (case totals.countingSince of
                            Just since ->
                                tv "since" [ ( "date", day (Just since) ) ]

                            Nothing ->
                                t "noPurchase"
                        )
                    ]
                ]
            , card False
                (t "remaining")
                (b [ testid "payback-remaining" ] [ text (money totals.remaining) ])
                [ bar totals.pct
                , small [ testid "payback-pct" ] [ text (tv "pctPaid" [ ( "pct", pct totals.pct ) ]) ]
                ]
            , card False
                (t "when")
                (b [ testid "payback-forecast" ]
                    [ text
                        (case ( totals.paidOffDate, totals.forecastDate ) of
                            ( Just paid, _ ) ->
                                day (Just paid)

                            ( Nothing, Just forecast ) ->
                                day (Just forecast)

                            ( Nothing, Nothing ) ->
                                "—"
                        )
                    ]
                )
                [ small []
                    [ text
                        (if totals.paidOffDate /= Nothing then
                            t "allPaid"

                         else if totals.forecastDate /= Nothing then
                            tv "atPace" [ ( "v", money data.savedPerDay ) ]

                         else
                            t "noPace"
                        )
                    ]
                ]
            ]
        , section [ class "pb-range", testid "payback-range" ]
            (List.concat
                [ [ div [ class "pb-range-head" ]
                        [ h3 [] [ text (t "savingsIn") ]
                        , div [ class "pb-ranges", attribute "role" "radiogroup" ]
                            (List.map
                                (\r ->
                                    button
                                        [ type_ "button"
                                        , attribute "role" "radio"
                                        , attribute "aria-checked"
                                            (if model.range == r then
                                                "true"

                                             else
                                                "false"
                                            )
                                        , classList [ ( "is-active", model.range == r ) ]
                                        , testid ("payback-range-" ++ Fmt.rangeId r)
                                        , onClick (SetRange r)
                                        ]
                                        [ text (t ("range." ++ Fmt.rangeId r)) ]
                                )
                                Fmt.rangeKeys
                            )
                        ]
                  ]
                , if model.range == Custom then
                    [ div [ class "pb-custom" ]
                        [ Html.input [ type_ "date", testid "payback-from", value model.from, Html.Attributes.max model.to, onInput SetFrom ] []
                        , span [] [ text "→" ]
                        , Html.input [ type_ "date", testid "payback-to", value model.to, Html.Attributes.min model.from, onInput SetTo ] []
                        ]
                    ]

                  else
                    []
                , [ div [ class "pb-range-nums" ]
                        [ div [] [ span [] [ text (t "used") ], b [ testid "payback-range-kwh" ] [ text (Fmt.kwhText data.rangeKwh) ] ]
                        , div [] [ span [] [ text (t "savedRange") ], b [ testid "payback-range-saved" ] [ text (money data.rangeSaved) ] ]
                        , div []
                            [ span [] [ text (t "perDay") ]
                            , b [ testid "payback-range-perday" ]
                                [ text
                                    (money
                                        (if days > 0 then
                                            data.rangeSaved / toFloat days

                                         else
                                            0
                                        )
                                    )
                                ]
                            ]
                        ]
                  ]
                , if days > 0 then
                    [ chart shared data ]

                  else
                    []
                , if data.missingDays > 0 then
                    [ p [ class "pb-note", testid "payback-missing" ]
                        [ text
                            (if data.missingDays == 1 then
                                t "missingOne"

                             else
                                tv "missing" [ ( "n", String.fromInt data.missingDays ) ]
                            )
                        ]
                    ]

                  else
                    []
                ]
            )
        , section [ class "pb-list" ]
            [ h3 [] [ text (t "order") ]
            , if count == 0 then
                p [ class "pb-note", testid "payback-empty" ] [ text (t "empty") ]

              else
                text ""
            , ol []
                (List.indexedMap
                    (\index it ->
                        li
                            [ classList [ ( "pb-item", True ), ( "is-paid", it.paidOffDate /= Nothing ) ]
                            , testid ("payback-item-" ++ it.deviceId)
                            , attribute "data-order" (String.fromInt (index + 1))
                            ]
                            [ div [ class "pb-item-order" ]
                                [ button [ type_ "button", disabled (index == 0 || model.busy /= Nothing), onClick (Move index -1), attribute "aria-label" (t "up"), testid "payback-up" ] [ text "↑" ]
                                , b [] [ text (String.fromInt (index + 1)) ]
                                , button [ type_ "button", disabled (index == count - 1 || model.busy /= Nothing), onClick (Move index 1), attribute "aria-label" (t "down"), testid "payback-down" ] [ text "↓" ]
                                ]
                            , div [ class "pb-item-main" ]
                                [ div [ class "pb-item-head" ]
                                    [ span [] [ text (DA.deviceIcon it.name it.kind ++ " "), b [] [ text it.name ] ]
                                    , span [ testid "payback-item-price" ] [ text (money it.price ++ " · " ++ day (Just it.purchaseDate)) ]
                                    ]
                                , bar it.pct
                                , small [ testid "payback-item-status" ]
                                    [ text
                                        (case it.paidOffDate of
                                            Just paid ->
                                                tv "paidOn" [ ( "date", day (Just paid) ) ]

                                            Nothing ->
                                                tv "pctPaid" [ ( "pct", pct it.pct ) ]
                                                    ++ " · "
                                                    ++ money it.remaining
                                                    ++ " "
                                                    ++ t "left"
                                                    ++ (case it.forecastDate of
                                                            Just forecast ->
                                                                " · " ++ tv "forecast" [ ( "date", day (Just forecast) ) ]

                                                            Nothing ->
                                                                ""
                                                       )
                                        )
                                    ]
                                ]
                            , button [ type_ "button", class "pb-link", onClick (EditDevice it.deviceId), testid "payback-item-edit" ] [ text (t "edit") ]
                            ]
                    )
                    data.items
                )
            ]
        , if List.isEmpty data.notCounted then
            text ""

          else
            Html.details [ class "pb-others", testid "payback-not-counted" ]
                [ Html.summary [] [ text (tv "notCounted" [ ( "n", String.fromInt (List.length data.notCounted) ) ]) ]
                , ul []
                    (List.map
                        (\d ->
                            li []
                                [ text (DA.deviceIcon d.name d.kind ++ " " ++ d.name)
                                , button [ type_ "button", class "pb-link", onClick (EditDevice d.deviceId), testid ("payback-add-" ++ d.deviceId) ] [ text (t "add") ]
                                ]
                        )
                        data.notCounted
                    )
                ]
        , case model.error of
            Just err ->
                p [ class "pb-error", testid "payback-error" ] [ text err ]

            Nothing ->
                text ""
        ]


{-| The money saved on each day of the period, as bars (hover a bar for its day).
-}
chart : Shared -> Data -> Html Msg
chart shared data =
    let
        money =
            Fmt.money data.currency

        day =
            Fmt.fmtDate shared.i18n.locale

        n =
            List.length data.perDay

        top =
            data.perDay |> List.map .value |> List.maximum |> Maybe.withDefault 0 |> max 0.01

        ( w, h ) =
            ( 600, 160 )

        slot =
            w / toFloat n

        barWidth =
            max 0.5 (slot * 0.8)

        bars =
            List.indexedMap
                (\index d ->
                    let
                        height =
                            max 0 (d.value / top) * h
                    in
                    Svg.rect
                        [ SA.x (String.fromFloat (toFloat index * slot + (slot - barWidth) / 2))
                        , SA.y (String.fromFloat (h - height))
                        , SA.width (String.fromFloat barWidth)
                        , SA.height (String.fromFloat height)
                        , SA.fill "#22c55e"
                        ]
                        [ Svg.title [] [ Svg.text (day (Just d.date) ++ ": " ++ money d.value ++ " · " ++ Fmt.kwhText d.kwh) ] ]
                )
                data.perDay

        edge pick =
            pick data.perDay |> Maybe.map (\d -> day (Just d.date)) |> Maybe.withDefault ""
    in
    div [ class "pb-chart", testid "payback-chart", attribute "data-days" (String.fromInt n) ]
        [ div [ class "pb-chart-top" ] [ text (money top) ]
        , Svg.svg
            [ SA.viewBox ("0 0 " ++ String.fromFloat w ++ " " ++ String.fromFloat h)
            , SA.preserveAspectRatio "none"
            , SA.class "pb-chart-bars"
            , attribute "role" "img"
            , attribute "aria-label" (Shared.t shared "payback.savingsIn")
            ]
            bars
        , div [ class "pb-chart-days" ] [ span [] [ text (edge List.head) ], span [] [ text (edge (List.reverse >> List.head)) ] ]
        ]
