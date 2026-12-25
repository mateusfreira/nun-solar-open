module Pages.Tv exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| NunSolar on a TV (Chromecast, smart-TV browser) — /tv, built as tv.html
(React src/tv/TvApp.tsx): the Energy Flow page's numbers, laid out to be read
from the sofa. Nothing here is clickable, and the page looks after itself: it
asks for fresh data on its own, keeps the last numbers while the server is
away (saying "Reconnecting…"), picks up a new house photo within 10 minutes,
and never needs a login screen.

Everything is sized in rem and the root font follows the screen (tv.css), so
720p, 1080p and 4K all show the same layout.

-}

import Api
import Dict exposing (Dict)
import Html exposing (Html, aside, b, div, footer, h2, header, i, label, li, main_, p, section, small, span, text, u, ul)
import Html.Attributes exposing (attribute, class, style)
import Http
import I18n
import Json.Decode as D
import Json.Encode as E
import Pages.Tv.Clock as Clock
import Pages.Tv.Flow as Flow exposing (BatteryState(..), FlowModel, FlowNode)
import Pages.Tv.Icons exposing (icon, weatherIcon, weatherKind)
import Pages.Tv.Storage as Storage exposing (BankView, SimResult, StorageRuntime)
import Pages.Tv.Words as Words exposing (RuntimeAnswer)
import Ports
import Shared exposing (Effect, Event, Shared, testid)
import Svg
import Svg.Attributes as SA
import Time


type alias Weather =
    { tempC : Maybe Float
    , code : Maybe Float
    , maxC : Maybe Float
    , minC : Maybe Float
    , rainPct : Maybe Float
    , sunrise : Maybe Int
    , sunset : Maybe Int
    , nextSunrise : Maybe Int
    }


type alias Model =
    { inputs : Storage.Inputs
    , weather : Maybe D.Value
    , photo : Maybe String

    -- When each source was last asked (key → ms); the key names the device, so a new device is asked at once.
    , asked : Dict String Int
    , linkUp : Bool
    , downSince : Maybe Int
    }


type Msg
    = Tick Time.Posix
    | GotEstimate (Result Http.Error Storage.Estimate)
    | GotV24 (Result Http.Error (List ( Int, Float )))
    | GotAnalysis (Result Http.Error Storage.Analysis)
    | GotNet (Result Http.Error (List ( Int, Float )))
    | GotSrnePv (Result Http.Error (List ( Int, Float )))
    | GotForecast (Result Http.Error (List ( String, Float )))
    | GotWeather (Result Http.Error D.Value)
    | FromJs D.Value


hour : Int
hour =
    3600000


init : Shared -> ( Model, Cmd Msg )
init s =
    let
        model =
            { inputs = { estimate = Nothing, v24Hist = Nothing, analysis = Nothing, netHist = Nothing, srnePvHist = Nothing, forecast = Nothing }
            , weather = Nothing
            , photo = Nothing
            , asked = Dict.empty
            , linkUp = False
            , downSince = Just s.now
            }

        ( m, cmd ) =
            poll s model
    in
    ( m, Cmd.batch [ cmd, Ports.js (E.object [ ( "kind", E.string "tv.live.open" ) ]) ] )


{-| The sources to ask, each with how often (React: usePolled intervals).
-}
sources : Shared -> List ( String, Int, Cmd Msg )
sources s =
    let
        ds =
            Storage.devicesFor s.devices

        now =
            s.now

        history id metric window toMsg =
            Api.getJson
                ("/api/devices/" ++ id ++ "/readings?metric=" ++ metric ++ "&from=" ++ String.fromInt (now - window) ++ "&to=" ++ String.fromInt now ++ "&limit=50000")
                Storage.historyDecoder
                toMsg

        mainCfg =
            ds.battery |> Maybe.andThen Storage.readStorageConfig

        b24Cfg =
            ds.srn |> Maybe.andThen Storage.readStorageConfig
    in
    List.filterMap identity
        [ Just ( "weather", 15 * 60000, Api.getJson "/api/forecast/weather" D.value GotWeather )
        , Just ( "photo", 10 * 60000, Ports.js (E.object [ ( "kind", E.string "tv.photo.check" ) ]) )
        , Just ( "forecast", 30 * 60000, Api.getJson "/api/forecast/solar" Storage.forecastDecoder GotForecast )
        , case ( mainCfg, ds.battery ) of
            ( Just cfg, Just bat ) ->
                if cfg.socSource == "inverter" then
                    Just ( bat.id ++ ":soc-estimate", 2 * 60000, Api.getJson ("/api/devices/" ++ bat.id ++ "/soc-estimate") Storage.estimateDecoder GotEstimate )

                else
                    Nothing

            _ ->
                Nothing
        , case ( b24Cfg, ds.srn ) of
            ( Just _, Just srn ) ->
                Just ( srn.id ++ ":battery_voltage", 5 * 60000, history srn.id "battery_voltage" hour GotV24 )

            _ ->
                Nothing
        , ds.fel |> Maybe.map (\fel -> ( fel.id ++ ":analysis", 30 * 60000, Api.getJson ("/api/devices/" ++ fel.id ++ "/solar-analysis?days=7") Storage.analysisDecoder GotAnalysis ))
        , ds.eco |> Maybe.map (\eco -> ( eco.id ++ ":output_power", 30 * 60000, history eco.id "output_power" (48 * hour) GotNet ))
        , ds.srn |> Maybe.map (\srn -> ( srn.id ++ ":pv_power", 30 * 60000, history srn.id "pv_power" (48 * hour) GotSrnePv ))
        ]


poll : Shared -> Model -> ( Model, Cmd Msg )
poll s model =
    let
        due =
            sources s
                |> List.filter
                    (\( key, every, _ ) ->
                        case Dict.get key model.asked of
                            Just last ->
                                s.now - last >= every

                            Nothing ->
                                True
                    )
    in
    ( { model | asked = List.foldl (\( key, _, _ ) d -> Dict.insert key s.now d) model.asked due }
    , Cmd.batch (List.map (\( _, _, cmd ) -> cmd) due)
    )


setInputs : Model -> (Storage.Inputs -> Storage.Inputs) -> Model
setInputs model f =
    { model | inputs = f model.inputs }


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update s msg model =
    let
        keep m =
            ( m, Cmd.none, [] )
    in
    case msg of
        Tick _ ->
            let
                ( m, cmd ) =
                    poll s model
            in
            ( m, cmd, [] )

        GotEstimate (Ok e) ->
            keep (setInputs model (\i -> { i | estimate = Just e }))

        GotV24 (Ok rows) ->
            keep (setInputs model (\i -> { i | v24Hist = Just rows }))

        GotAnalysis (Ok a) ->
            keep (setInputs model (\i -> { i | analysis = Just a }))

        GotNet (Ok rows) ->
            keep (setInputs model (\i -> { i | netHist = Just rows }))

        GotSrnePv (Ok rows) ->
            keep (setInputs model (\i -> { i | srnePvHist = Just rows }))

        GotForecast (Ok f) ->
            keep (setInputs model (\i -> { i | forecast = Just f }))

        GotWeather (Ok v) ->
            keep { model | weather = Just v }

        -- Keep the last good value.
        GotEstimate (Err _) ->
            keep model

        GotV24 (Err _) ->
            keep model

        GotAnalysis (Err _) ->
            keep model

        GotNet (Err _) ->
            keep model

        GotSrnePv (Err _) ->
            keep model

        GotForecast (Err _) ->
            keep model

        GotWeather (Err _) ->
            keep model

        FromJs v ->
            case D.decodeValue (D.field "kind" D.string) v of
                Ok "tv.photo" ->
                    keep { model | photo = D.decodeValue (D.field "url" (D.nullable D.string)) v |> Result.withDefault Nothing }

                Ok "tv.live" ->
                    let
                        up =
                            D.decodeValue (D.field "connected" D.bool) v |> Result.withDefault False
                    in
                    if up then
                        keep { model | linkUp = True, downSince = Nothing }

                    else if model.linkUp || model.downSince == Nothing then
                        keep { model | linkUp = False, downSince = Just s.now }

                    else
                        keep model

                _ ->
                    keep model


{-| The weather answer, read for "today" in the house's timezone (decoded at view time, so the day is right).
-}
readWeather : Shared -> D.Value -> Weather
readWeather s v =
    let
        w path =
            D.decodeValue (D.at ("weather" :: path) D.float) v |> Result.toMaybe

        list path dec =
            D.decodeValue (D.at ("weather" :: path) (D.list (D.nullable dec))) v |> Result.withDefault []

        days =
            list [ "daily", "time" ] D.string

        today =
            Clock.dayKey s.zone s.now

        idx =
            days |> List.indexedMap Tuple.pair |> List.filter (\( _, d ) -> d == Just today) |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault 0

        nth i l =
            l |> List.drop i |> List.head |> Maybe.andThen identity

        time path i =
            list path D.string |> nth i |> Maybe.andThen (Clock.parseLocal s.zone)
    in
    { tempC = w [ "current", "temperature_2m" ]
    , code =
        case w [ "current", "weathercode" ] of
            Just c ->
                Just c

            Nothing ->
                w [ "current", "weather_code" ]
    , maxC = list [ "daily", "temperature_2m_max" ] D.float |> nth idx
    , minC = list [ "daily", "temperature_2m_min" ] D.float |> nth idx
    , rainPct = list [ "daily", "precipitation_probability_max" ] D.float |> nth idx
    , sunrise = time [ "daily", "sunrise" ] idx
    , sunset = time [ "daily", "sunset" ] idx
    , nextSunrise = time [ "daily", "sunrise" ] (idx + 1)
    }


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.batch [ Time.every 1000 Tick, Ports.fromJs FromJs ]


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing



-- VIEW


type alias T =
    String -> List ( String, String ) -> String


bankColor : String -> String
bankColor key =
    case key of
        "main" ->
            "#22c55e"

        "b24" ->
            "#3b82f6"

        _ ->
            "#06b6d4"


{-| Watts as a big number and a small unit.
-}
power : Float -> ( String, String )
power w =
    if abs w >= 1000 then
        ( toFixed1 (w / 1000), "kW" )

    else
        ( String.fromInt (round w), "W" )


toFixed1 : Float -> String
toFixed1 =
    Flow.toFixed 1


toFixed2 : Float -> String
toFixed2 =
    Flow.toFixed 2


powerText : Float -> String
powerText w =
    let
        ( v, unitText ) =
            power w
    in
    v ++ " " ++ unitText


kwh : Float -> String
kwh wh =
    toFixed1 (wh / 1000)


{-| How long ago, short enough for a TV: minutes under an hour, then hours/days.
-}
ago : Int -> String
ago ms =
    if ms < hour then
        String.fromInt (max 1 (round (toFloat ms / 60000))) ++ " min"

    else
        Storage.fmtDuration ms


isPt : Shared -> Bool
isPt s =
    s.i18n.locale == I18n.PtBR


view : Shared -> Model -> Html Msg
view s model =
    let
        t key vars =
            Shared.tv s key vars

        offline =
            case model.downSince of
                Just since ->
                    s.now - since >= 20000

                Nothing ->
                    False

        hasData =
            not (List.isEmpty s.devices) && not (Dict.isEmpty s.readings)
    in
    if not hasData then
        div [ class "tv-message", testid "tv-loading" ]
            [ icon "sun" "tv-logo"
            , span []
                [ text
                    (if offline then
                        t "tv.reconnecting" []

                     else
                        t "energyflow.loading" []
                    )
                ]
            ]

    else
        let
            now =
                s.now

            model0 =
                Flow.build s.readings s.devices now

            storage =
                Storage.compute s.zone now s.readings s.devices model.inputs

            -- Our own battery estimate everywhere, exactly like the Energy Flow page.
            m =
                case storage.main |> Maybe.andThen .socPct of
                    Just soc ->
                        let
                            f =
                                model0.felicity
                        in
                        { model0 | felicity = { f | soc = Just soc } }

                    Nothing ->
                        model0

            anyStale =
                List.any (\n -> n.id /= Nothing && n.stale) [ m.felicity.node, m.ecoflow.node, m.srne.node ]

            srneNeedsAttention =
                case m.srne.health of
                    Just h ->
                        List.member h.state [ "stuck", "battery_disconnected", "fault" ]

                    Nothing ->
                        False

            pill =
                if offline then
                    ( "alert", t "tv.reconnecting" [] )

                else if srneNeedsAttention then
                    ( "alert", t "energyflow.srneFault.pill" [] )

                else if anyStale then
                    ( "warn", t "energyflow.someStale" [] )

                else
                    ( "ok", t "energyflow.live" [] )
        in
        div
            [ class
                ("tv-root "
                    ++ (if model.photo /= Nothing then
                            "has-photo"

                        else
                            ""
                       )
                )
            , testid "tv-dashboard"
            ]
            [ case model.photo of
                Just url ->
                    div [ class "tv-photo", testid "tv-photo", style "background-image" ("url(\"" ++ url ++ "\")") ] []

                Nothing ->
                    text ""
            , div [ class "tv-frame" ]
                [ viewHeader s t now (Words.describe t m { storage | sim = Nothing } now) pill (Maybe.map (readWeather s) model.weather)
                , main_ [ class "tv-main" ]
                    [ flowBoard t m storage now
                    , aside [ class "tv-side" ]
                        [ storedCard t storage
                        , runtimeCard s t storage now
                        ]
                    ]
                , footer [ class "tv-footer", testid "tv-footer" ]
                    (List.map
                        (\c ->
                            span
                                [ class
                                    ("tv-chip"
                                        ++ (case c.tone of
                                                Just tone ->
                                                    " tone-" ++ tone

                                                Nothing ->
                                                    ""
                                           )
                                    )
                                , testid ("tv-chip-" ++ c.key)
                                ]
                                [ icon c.icon "", text c.text ]
                        )
                        (chips t m now)
                    )
                ]
            ]



-- header


viewHeader : Shared -> T -> Int -> String -> ( String, String ) -> Maybe Weather -> Html Msg
viewHeader s t now sentence ( tone, pillText ) weather =
    let
        zone =
            s.zone

        hm ts =
            Clock.hm24 zone ts

        h =
            Clock.hour zone now

        night =
            case weather |> Maybe.map (\w -> ( w.sunrise, w.sunset )) of
                Just ( Just rise, Just set ) ->
                    now < rise || now > set

                _ ->
                    h < 6 || h >= 18

        afterSunrise w =
            case w.sunset of
                Just set ->
                    if now < set then
                        Just (t "tv.sunset" [ ( "time", hm set ) ])

                    else
                        w.nextSunrise |> Maybe.map (\n -> t "tv.sunrise" [ ( "time", hm n ) ])

                Nothing ->
                    w.nextSunrise |> Maybe.map (\n -> t "tv.sunrise" [ ( "time", hm n ) ])

        sunLine =
            weather
                |> Maybe.andThen
                    (\w ->
                        case w.sunrise of
                            Just rise ->
                                if now < rise then
                                    Just (t "tv.sunrise" [ ( "time", hm rise ) ])

                                else
                                    afterSunrise w

                            Nothing ->
                                afterSunrise w
                    )
    in
    header [ class "tv-header" ]
        [ div [ class "tv-brand" ]
            [ div [ class "tv-brand-row" ]
                [ icon "sun" "tv-logo"
                , span [ class "tv-brand-name" ] [ text "NunSolar" ]
                , span [ class ("tv-pill tone-" ++ tone), testid "tv-status" ] [ i [] [], text pillText ]
                ]
            , p [ class "tv-sentence", testid "tv-sentence" ] [ text sentence ]
            ]
        , case weather |> Maybe.andThen (\w -> w.tempC |> Maybe.map (\temp -> ( w, temp ))) of
            Just ( w, temp ) ->
                div [ class "tv-weather", testid "tv-weather" ]
                    [ weatherIcon (weatherKind w.code night) "tv-weather-icon"
                    , div []
                        ([ b [] [ text (String.fromInt (round temp) ++ "°") ]
                         , small []
                            [ text
                                ((case ( w.maxC, w.minC ) of
                                    ( Just mx, Just mn ) ->
                                        String.fromInt (round mn) ++ "° / " ++ String.fromInt (round mx) ++ "°"

                                    _ ->
                                        ""
                                 )
                                    ++ (case w.rainPct of
                                            Just r ->
                                                if r >= 20 then
                                                    " · " ++ t "tv.rain" [ ( "p", String.fromInt (round r) ) ]

                                                else
                                                    ""

                                            Nothing ->
                                                ""
                                       )
                                )
                            ]
                         ]
                            ++ (case sunLine of
                                    Just line ->
                                        [ small [] [ text line ] ]

                                    Nothing ->
                                        []
                               )
                        )
                    ]

            Nothing ->
                text ""
        , div [ class "tv-clock" ]
            [ b [ testid "tv-clock" ] [ text (hm now) ]
            , small [ testid "tv-date" ] [ text (Clock.dateLong (isPt s) zone now) ]
            ]
        ]



-- power flow


wire : Float -> Bool -> String -> String -> Html msg
wire watts reverse tone tid =
    let
        on =
            watts > Flow.idleWatts

        seconds =
            if watts > 2000 then
                "0.7"

            else if watts > 800 then
                "1"

            else if watts > 200 then
                "1.5"

            else
                "2.2"
    in
    div
        [ class
            ("tv-wire tone-"
                ++ tone
                ++ (if on then
                        " is-on"

                    else
                        ""
                   )
                ++ (if reverse then
                        " is-rev"

                    else
                        ""
                   )
            )
        , testid tid
        , attribute "data-flow"
            (if not on then
                "off"

             else if reverse then
                "reverse"

             else
                "forward"
            )
        ]
        (if on then
            [ i [ style "animation-duration" (seconds ++ "s") ] [] ]

         else
            []
        )


flowNode :
    { tid : String, iconName : String, title : String, value : String, unit : String, sub : Maybe String, tone : String, note : Maybe String }
    -> List (Html msg)
    -> Html msg
flowNode o children =
    section
        [ class
            ("tv-node tone-"
                ++ o.tone
                ++ (if o.note /= Nothing then
                        " is-stale"

                    else
                        ""
                   )
            )
        , testid o.tid
        ]
        ([ h2 [] [ icon o.iconName "", text o.title ]
         , p [ class "tv-node-value" ] [ b [ testid (o.tid ++ "-value") ] [ text o.value ], span [] [ text o.unit ] ]
         ]
            ++ children
            ++ (case o.sub of
                    Just sub ->
                        [ p [ class "tv-node-sub", testid (o.tid ++ "-sub") ] [ text sub ] ]

                    Nothing ->
                        []
               )
            ++ (case o.note of
                    Just note ->
                        [ p [ class "tv-node-note", testid (o.tid ++ "-note") ] [ icon "alert" "", text note ] ]

                    Nothing ->
                        []
               )
        )


stateName : BatteryState -> String
stateName st =
    case st of
        Charging ->
            "charging"

        Discharging ->
            "discharging"

        Idle ->
            "idle"


batteryWords : T -> BatteryState -> Float -> String
batteryWords t st w =
    case st of
        Charging ->
            t "energyflow.battery.charging" [ ( "w", powerText (abs w) ) ]

        Discharging ->
            t "energyflow.battery.discharging" [ ( "w", powerText (abs w) ) ]

        Idle ->
            t "energyflow.battery.resting" []


staleNote : T -> Int -> FlowNode -> Maybe String
staleNote t now n =
    if n.id == Nothing || not n.stale then
        Nothing

    else
        case n.updatedAt of
            Just u ->
                Just (Words.plain (t "energyflow.stale" [ ( "ago", ago (now - u) ) ]))

            Nothing ->
                Just (Words.plain (t "energyflow.noData" []))


flowBoard : T -> FlowModel -> StorageRuntime -> Int -> Html msg
flowBoard t m s now =
    let
        sunW =
            m.sunToFelicity + m.sunToSrne

        ( sunV, sunU ) =
            power sunW

        ( houseV, houseU ) =
            power m.felicityToHouse

        ( netV, netU ) =
            power m.ecoflowToNetwork

        mainSoc =
            case s.main |> Maybe.andThen .socPct of
                Just x ->
                    Just x

                Nothing ->
                    m.felicity.soc

        ecoSoc =
            case s.eco |> Maybe.andThen .socPct of
                Just x ->
                    Just x

                Nothing ->
                    m.ecoflow.soc

        -- Only the states worth a glance; "passing through" is the normal one.
        ecoWords =
            if m.ecoflow.node.stale then
                ""

            else
                case m.ecoflow.batteryState of
                    Discharging ->
                        " · " ++ t "energyflow.eco.discharging" []

                    Charging ->
                        " · " ++ t "energyflow.battery.chargingShort" []

                    Idle ->
                        ""

        batteryTone =
            stateName m.felicity.batteryState
    in
    div [ class "tv-flow", testid "tv-flow" ]
        [ flowNode
            { tid = "tv-sun"
            , iconName = "sun"
            , title = t "tv.sun" []
            , value = sunV
            , unit = sunU
            , tone =
                if sunW > Flow.idleWatts then
                    "sun"

                else
                    "idle"
            , sub =
                if sunW > Flow.idleWatts then
                    if m.srne.node.id /= Nothing then
                        Just ("Felicity " ++ powerText m.sunToFelicity ++ " · SRNE " ++ powerText m.sunToSrne)

                    else
                        Nothing

                else
                    Just (t "energyflow.label.night" [])
            , note = staleNote t now m.felicity.node
            }
            []
        , wire sunW False "sun" "tv-wire-sun"
        , div [ class "tv-bus" ] [ span [] [ icon "bolt" "" ] ]
        , wire m.felicityToHouse False "house" "tv-wire-house"
        , flowNode
            { tid = "tv-house"
            , iconName = "house"
            , title = t "energyflow.house" []
            , value = houseV
            , unit = houseU
            , tone = "house"
            , sub = Just (t "energyflow.label.houseSub" [])
            , note = Nothing
            }
            []
        , flowNode
            { tid = "tv-battery"
            , iconName = "battery"
            , title = t "energyflow.bank.main" []
            , value =
                case mainSoc of
                    Just x ->
                        String.fromInt (round x)

                    Nothing ->
                        "—"
            , unit = "%"
            , tone = batteryTone
            , sub = Just (batteryWords t m.felicity.batteryState m.felicityToBattery)
            , note = Nothing
            }
            [ div [ class "tv-soc" ] [ i [ style "width" (String.fromFloat (clamp 0 100 (Maybe.withDefault 0 mainSoc)) ++ "%") ] [] ] ]

        -- Drawn battery → bus; charging flows the other way.
        , wire (abs m.felicityToBattery) (m.felicityToBattery > 0) batteryTone "tv-wire-battery"
        , wire m.ecoflowToNetwork False "network" "tv-wire-network"
        , flowNode
            { tid = "tv-network"
            , iconName = "network"
            , title = t "energyflow.network" []
            , value = netV
            , unit = netU
            , tone = "network"
            , sub =
                if m.ecoflow.node.id /= Nothing then
                    Just ("EcoFlow " ++ Words.pct ecoSoc ++ ecoWords)

                else if List.isEmpty m.network.names then
                    Nothing

                else
                    Just (String.join " + " m.network.names)
            , note = staleNote t now m.ecoflow.node
            }
            []
        ]



-- storage + runtime


storedCard : T -> StorageRuntime -> Html msg
storedCard t s =
    let
        banks =
            List.filterMap identity [ s.main, s.b24, s.eco ]

        name key =
            case key of
                "main" ->
                    t "energyflow.bank.main" []

                "b24" ->
                    t "energyflow.bank.b24" []

                _ ->
                    "EcoFlow"

        socWidth : BankView -> String
        socWidth bk =
            String.fromFloat (clamp 0 100 (Maybe.withDefault 0 bk.socPct)) ++ "%"
    in
    if List.isEmpty banks then
        text ""

    else
        section [ class "tv-card", testid "tv-stored" ]
            [ h2 [] [ text (t "energyflow.stored" []) ]
            , p [ class "tv-total" ]
                [ b [ testid "tv-total-stored" ] [ text (kwh s.totalStoredWh) ]
                , span [] [ text "kWh" ]
                , small []
                    [ text (t "energyflow.of" [] ++ " " ++ kwh s.totalCapacityWh ++ " kWh · ")
                    , span [ testid "tv-total-pct" ] [ text (String.fromInt (round s.totalPct) ++ "%") ]
                    ]
                ]
            , div [ class "tv-bar" ]
                (List.map
                    (\bk ->
                        div [ class "tv-seg", style "flex-grow" (String.fromFloat bk.capacityWh) ]
                            [ i [ style "width" (socWidth bk), style "background" (bankColor bk.key) ] []
                            , u [ style "width" (String.fromFloat bk.cutoffPct ++ "%") ] []
                            ]
                    )
                    banks
                )
            , ul [ class "tv-banks" ]
                (List.map
                    (\bk ->
                        li [ testid ("tv-bank-" ++ bk.key) ]
                            [ i [ style "background" (bankColor bk.key) ] []
                            , span [] [ text (name bk.key) ]
                            , small [] [ text (kwh bk.storedWh ++ " kWh") ]
                            -- Batteries silent for over an hour: their last value, marked as old.
                            , if bk.stale then
                                b [ testid ("tv-bank-" ++ bk.key ++ "-pct"), class "is-stale" ] [ text ("⏱ " ++ Words.pct bk.socPct) ]

                              else
                                b [ testid ("tv-bank-" ++ bk.key ++ "-pct") ] [ text (Words.pct bk.socPct) ]
                            ]
                    )
                    banks
                )
            ]


runtimeRow : String -> String -> String -> RuntimeAnswer -> Html msg
runtimeRow tid iconName title a =
    li
        [ class
            (if a.ok then
                "is-ok"

             else
                "is-warn"
            )
        , testid tid
        ]
        [ icon iconName ""
        , div []
            [ label [] [ text title ]
            , b []
                ((if a.ok then
                    [ icon "check" "" ]

                  else
                    []
                 )
                    ++ [ text (Words.plain a.big) ]
                )
            , small [] [ text a.small ]
            ]
        ]


runtimeCard : Shared -> T -> StorageRuntime -> Int -> Html msg
runtimeCard s t storage now =
    section [ class "tv-card tv-runtime", testid "tv-runtime" ]
        (h2 [] [ text (t "energyflow.howLong" []) ]
            :: (case Words.runtimeWords t (isPt s) s.zone storage now of
                    Just words ->
                        [ ul []
                            [ runtimeRow "tv-runtime-house" "house" (t "energyflow.house" []) words.house
                            , runtimeRow "tv-runtime-network" "network" (t "energyflow.network" []) words.network
                            ]
                        , case storage.sim of
                            Just sim ->
                                timeline s sim storage.totalCapacityWh now

                            Nothing ->
                                text ""
                        ]

                    Nothing ->
                        [ p [ class "tv-muted", testid "tv-runtime-loading" ] [ text (t "energyflow.runtime.loading" []) ] ]
               )
        )


{-| Stored energy over the simulated next 3 days: one stacked band per battery,
nights shaded. The day names and the "house out" dot are HTML on top of the
drawing, so they keep their shape however it is stretched.
-}
timeline : Shared -> SimResult -> Float -> Int -> Html msg
timeline s sim totalWh now =
    let
        w =
            400

        h =
            60

        pts =
            sim.points

        n =
            List.length pts

        t0 =
            List.head pts |> Maybe.map .t |> Maybe.withDefault now

        t1 =
            List.head (List.reverse pts) |> Maybe.map .t |> Maybe.withDefault now

        spanMs =
            toFloat (max 1 (t1 - t0))

        sx ts =
            toFloat (ts - t0) / spanMs * w

        sy wh =
            h - (wh / max 1 totalWh) * (h - 3)

        fx v =
            String.fromFloat (toFloat (round (v * 10)) / 10)

        left ts =
            String.fromFloat (toFloat (round (toFloat (ts - t0) / spanMs * 100 * 100)) / 100) ++ "%"

        area lo hi =
            let
                top =
                    List.indexedMap
                        (\idx pt ->
                            (if idx == 0 then
                                "M"

                             else
                                "L"
                            )
                                ++ fx (sx pt.t)
                                ++ ","
                                ++ fx (sy (hi pt))
                        )
                        pts

                bottom =
                    List.reverse pts |> List.map (\pt -> "L" ++ fx (sx pt.t) ++ "," ++ fx (sy (lo pt)))
            in
            String.concat top ++ String.concat bottom ++ "Z"

        nights =
            let
                step pt ( start, acc ) =
                    if pt.mainSolarW <= 1 && start == Nothing then
                        ( Just pt.t, acc )

                    else if pt.mainSolarW > 1 then
                        case start of
                            Just a ->
                                ( Nothing, ( a, pt.t ) :: acc )

                            Nothing ->
                                ( Nothing, acc )

                    else
                        ( start, acc )

                ( open, done ) =
                    List.foldl step ( Nothing, [] ) pts
            in
            List.reverse
                (case open of
                    Just a ->
                        ( a, t1 ) :: done

                    Nothing ->
                        done
                )

        -- Local midnights after the start; a day that starts in the last sliver has no room for its name.
        firstMidnight =
            Clock.parseLocal s.zone (Clock.dayKey s.zone t0) |> Maybe.map (\midnight -> midnight + 24 * hour) |> Maybe.withDefault (t0 + 24 * hour)

        midnights =
            let
                go ts acc =
                    if ts < t1 - 6 * hour then
                        go (ts + 24 * hour) (ts :: acc)

                    else
                        List.reverse acc
            in
            go firstMidnight []
    in
    if n < 2 then
        text ""

    else
        div [ class "tv-timeline", testid "tv-timeline", attribute "aria-hidden" "true" ]
            [ div [ class "tv-timeline-plot" ]
                ([ Svg.svg [ SA.viewBox ("0 0 " ++ String.fromInt w ++ " " ++ String.fromInt h), SA.preserveAspectRatio "none" ]
                    (List.map
                        (\( a, bEnd ) ->
                            Svg.rect [ SA.x (String.fromFloat (sx a)), SA.y "0", SA.width (String.fromFloat (max 0 (sx bEnd - sx a))), SA.height (String.fromInt h), SA.class "tv-night" ] []
                        )
                        nights
                        ++ [ Svg.path [ SA.d (area (\_ -> 0) .mainWh), SA.fill (bankColor "main") ] []
                           , Svg.path [ SA.d (area .mainWh (\pt -> pt.mainWh + pt.b24Wh)), SA.fill (bankColor "b24") ] []
                           , Svg.path [ SA.d (area (\pt -> pt.mainWh + pt.b24Wh) (\pt -> pt.mainWh + pt.b24Wh + pt.ecoWh)), SA.fill (bankColor "eco") ] []
                           ]
                    )
                 , i [ class "tv-now", style "left" (left (min t1 (max t0 now))) ] []
                 ]
                    ++ (case sim.houseOutAt of
                            Just out ->
                                if out <= t1 then
                                    [ i [ class "tv-out", style "left" (left out), testid "tv-timeline-out" ] [] ]

                                else
                                    []

                            Nothing ->
                                []
                       )
                )
            , div [ class "tv-days" ]
                (List.map (\ts -> span [ style "left" (left ts) ] [ text (Clock.weekdayShort (isPt s) s.zone ts) ]) midnights)
            ]



-- footer


type alias Chip =
    { key : String, icon : String, text : String, tone : Maybe String }


chips : T -> FlowModel -> Int -> List Chip
chips t m now =
    let
        fault =
            case m.srne.health of
                Just h ->
                    if h.state /= "ok" then
                        let
                            what =
                                if h.state == "warning" then
                                    case h.faults of
                                        f :: _ ->
                                            Words.srneFaultName t f

                                        [] ->
                                            t "energyflow.srneFault.warning" []

                                else
                                    Words.plain (t ("energyflow.srneFault." ++ h.state) [])
                        in
                        [ { key = "srne-fault"
                          , icon = "alert"
                          , text = "SRNE · " ++ what
                          , tone =
                                Just
                                    (if h.state == "warning" then
                                        "warn"

                                     else
                                        "alert"
                                    )
                          }
                        ]

                    else
                        []

                Nothing ->
                    []

        stale name n =
            if n.id /= Nothing && n.stale then
                [ { key = "stale-" ++ name
                  , icon = "alert"
                  , tone = Just "warn"
                  , text =
                        name
                            ++ " · "
                            ++ (case n.updatedAt of
                                    Just at ->
                                        Words.plain (t "energyflow.stale" [ ( "ago", ago (now - at) ) ])

                                    Nothing ->
                                        Words.plain (t "energyflow.noData" [])
                               )
                  }
                ]

            else
                []

        plug =
            if m.plug24.node.id /= Nothing then
                [ { key = "plug24"
                  , icon = "plug"
                  , tone =
                        if m.plug24On then
                            Just "on"

                        else
                            Nothing
                  , text =
                        m.plug24.name
                            ++ " · "
                            ++ (if m.plug24On then
                                    if m.felicityToPlug24 > Flow.idleWatts then
                                        "ON · " ++ powerText m.felicityToPlug24

                                    else
                                        "ON"

                                else
                                    "OFF"
                               )
                  }
                ]

            else
                []

        today =
            case ( m.srne.node.id, m.srne.generatedTodayKwh ) of
                ( Just _, Just k ) ->
                    if not m.srne.node.stale then
                        [ { key = "srne-today", icon = "sun", tone = Nothing, text = "SRNE · " ++ t "energyflow.label.kwhToday" [ ( "kwh", toFixed2 k ) ] } ]

                    else
                        []

                _ ->
                    []
    in
    fault ++ stale "Felicity" m.felicity.node ++ stale "SRNE" m.srne.node ++ stale "EcoFlow" m.ecoflow.node ++ plug ++ today
