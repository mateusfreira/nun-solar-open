module Pages.EnergyFlow exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| The Energy Flow home page: the animated scene of the off-grid system, the
stored energy and "how long can we last?", the quick controls of the SRNE and
the EcoFlow, the 24 V bank's batteries, and every device under it.

`?at=<ISO | epoch ms>` replays a past moment: frozen clock, readings as of
that moment, no polling.

-}

import Api exposing (Device, Readings)
import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, aside, button, div, h1, header, i, img, input, label, li, p, section, small, span, text, ul)
import Html.Attributes exposing (attribute, class, style, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn)
import Http
import I18n
import Json.Decode as D
import Pages.EnergyFlow.BankDetail as BankDetail
import Pages.EnergyFlow.Controls as Controls
import Pages.EnergyFlow.Forecast as Forecast
import Pages.EnergyFlow.FlowModel as FM exposing (BatteryState(..), FlowModel)
import Pages.EnergyFlow.Fmt as Fmt exposing (pct)
import Pages.EnergyFlow.LocalTime as LocalTime
import Pages.EnergyFlow.Runtime exposing (SimResult)
import Pages.EnergyFlow.Scene as Scene exposing (Kind(..), LabelAlert)
import Pages.EnergyFlow.Sentence as Sentence
import Pages.EnergyFlow.Srne as Srne
import Pages.EnergyFlow.Storage as Storage exposing (BankView, StorageRuntime)
import Shared exposing (Effect, Event, Shared, testid)
import Svg exposing (Svg)
import Svg.Attributes as SA
import Task
import Time
import TimeFmt
import Ui.DeviceHistory as DH
import Ui.EnergyFlowDevices as Devices
import Url


type alias Model =
    { replayAt : Maybe Int
    , zone : Maybe Time.Zone
    , replayReadings : Maybe Readings
    , whatIfOn : Bool
    , overrides : Dict String Float
    , control : Maybe Controls.Model
    , bankOpen : Maybe String
    , bankHistory : Maybe DH.Model
    , photoKnown : Maybe String
    , photoLoading : Maybe String
    , photo : Maybe String
    , photoChecked : Int
    , polls : Dict String Int
    , estimate : Maybe Storage.Estimate
    , v24Hist : Maybe (List Storage.Row)
    , analysis : Maybe Storage.Analysis
    , netHist : Maybe (List Storage.Row)
    , srnePvHist : Maybe (List Storage.Row)
    , forecast : Maybe (List ( String, Float ))
    , energyForecast : Maybe Forecast.Summary
    , sparks : Dict Int (List Storage.Row)
    , devicesUi : Devices.Model
    , sentFirstRun : Bool
    }


type Msg
    = Tick Time.Posix
    | ZoneLoaded Time.Zone
    | ReplayLoaded (Result Http.Error Readings)
    | Polled PollResult
    | PhotoAnswer (Result Http.Error (Maybe String))
    | PhotoLoaded String
    | PhotoFailed String
    | Visibility Browser.Events.Visibility
    | ToggleWhatIf
    | SetOverride String (Maybe Float)
    | OpenControl Controls.Kind
    | ControlMsg Controls.Msg
    | OpenBank String
    | CloseBank
    | BankHistoryShow String
    | BankHistoryMsg DH.Msg
    | DevicesMsg Devices.Msg
    | NoOp


type PollResult
    = GotEstimate (Result Http.Error Storage.Estimate)
    | GotV24 (Result Http.Error (List Storage.Row))
    | GotAnalysis (Result Http.Error Storage.Analysis)
    | GotNet (Result Http.Error (List Storage.Row))
    | GotSrnePv (Result Http.Error (List Storage.Row))
    | GotForecast (Result Http.Error (List ( String, Float )))
    | GotEnergyForecast (Result Http.Error Forecast.Summary)
    | GotSpark Int (Result Http.Error (List Storage.Row))


queryParam : String -> Url.Url -> Maybe String
queryParam name url =
    url.query
        |> Maybe.andThen
            (\q ->
                String.split "&" q
                    |> List.filterMap
                        (\kv ->
                            case String.split "=" kv of
                                k :: rest ->
                                    if k == name then
                                        let
                                            raw =
                                                String.join "=" rest |> String.replace "+" " "
                                        in
                                        Just (Url.percentDecode raw |> Maybe.withDefault raw)

                                    else
                                        Nothing

                                [] ->
                                    Nothing
                        )
                    |> List.head
            )


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        replayAt =
            queryParam "at" shared.url |> Maybe.andThen (LocalTime.parseAt shared.zone)

        model =
            { replayAt = replayAt
            , zone = Nothing
            , replayReadings = Nothing
            , whatIfOn = False
            , overrides = Dict.empty
            , control = Nothing
            , bankOpen = Nothing
            , bankHistory = Nothing
            , photoKnown = Nothing
            , photoLoading = Nothing
            , photo = Nothing
            , photoChecked = shared.now
            , polls = Dict.empty
            , estimate = Nothing
            , v24Hist = Nothing
            , analysis = Nothing
            , netHist = Nothing
            , srnePvHist = Nothing
            , forecast = Nothing
            , energyForecast = Nothing
            , sparks = Dict.empty
            , devicesUi = Devices.init
            , sentFirstRun = False
            }

        ( polled, pollCmd ) =
            runPolls shared model
    in
    ( polled
    , Cmd.batch
        [ Task.map2 Tuple.pair Time.getZoneName Time.here
            |> Task.perform
                (\( name, here ) ->
                    ZoneLoaded
                        (case name of
                            Time.Name n ->
                                TimeFmt.zoneFor (Just n) here

                            Time.Offset _ ->
                                here
                        )
                )
        , case replayAt of
            Just at ->
                Api.getJson ("/api/readings/latest?at=" ++ String.fromInt at) Api.latestDecoder ReplayLoaded

            Nothing ->
                Cmd.none
        , checkPhoto
        , pollCmd
        ]
    )


checkPhoto : Cmd Msg
checkPhoto =
    Api.getJson "/api/cast/background" (D.oneOf [ D.field "background" (D.nullable D.string), D.succeed Nothing ]) PhotoAnswer



-- Data the page reads


zoneOf : Shared -> Model -> Time.Zone
zoneOf shared model =
    Maybe.withDefault shared.zone model.zone


nowOf : Shared -> Model -> Int
nowOf shared model =
    Maybe.withDefault shared.now model.replayAt


readingsOf : Shared -> Model -> Readings
readingsOf shared model =
    case model.replayAt of
        Just _ ->
            Maybe.withDefault Dict.empty model.replayReadings

        Nothing ->
            shared.readings


find : (a -> Bool) -> List a -> Maybe a
find f xs =
    List.filter f xs |> List.head


type alias PollSpec =
    { key : String, every : Int, cmd : Cmd Msg }


historyUrl : String -> String -> Int -> Int -> Int -> String
historyUrl id metric from to limit =
    "/api/devices/" ++ id ++ "/readings?metric=" ++ metric ++ "&from=" ++ String.fromInt from ++ "&to=" ++ String.fromInt to ++ "&limit=" ++ String.fromInt limit


pollSpecs : Shared -> Model -> List PollSpec
pollSpecs shared model =
    let
        devices =
            shared.devices

        enabled =
            List.filter .enabled devices

        fel =
            find (\d -> d.kind == "felicity_inverter") enabled

        eco =
            find (\d -> d.kind == "ecoflow_delta") enabled

        srn =
            find (\d -> d.kind == "srne_controller") enabled

        batteryDev =
            Storage.mainBatteryDevice devices

        mainCfg =
            batteryDev |> Maybe.andThen Storage.readStorageConfig

        b24Cfg =
            srn |> Maybe.andThen Storage.readStorageConfig

        now =
            nowOf shared model

        hour =
            3600000

        minute =
            60000

        zone =
            zoneOf shared model

        hist key id metric window every toMsg =
            { key = key ++ ":" ++ id ++ ":" ++ String.fromInt window
            , every = every
            , cmd = Api.getJson (historyUrl id metric (now - window) now 50000) Storage.rowsDecoder (Polled << toMsg)
            }

        felReadings =
            fel |> Maybe.andThen (\f -> Dict.get f.id (readingsOf shared model))

        sparkIdx =
            case felReadings of
                Just r ->
                    [ 1, 2, 3, 4 ] |> List.filter (\n -> Dict.member ("inverter_stage_temperature_" ++ String.fromInt n) r || Dict.member ("inverter_temperature_" ++ String.fromInt n) r)

                Nothing ->
                    []
    in
    List.filterMap identity
        [ case ( mainCfg, batteryDev ) of
            ( Just cfg, Just bd ) ->
                if cfg.socSource == "inverter" then
                    Just
                        { key = "est:" ++ bd.id
                        , every = 2 * minute
                        , cmd =
                            Api.getJson
                                ("/api/devices/"
                                    ++ bd.id
                                    ++ "/soc-estimate"
                                    ++ (case model.replayAt of
                                            Just at ->
                                                "?at=" ++ String.fromInt at

                                            Nothing ->
                                                ""
                                       )
                                )
                                Storage.estimateDecoder
                                (Polled << GotEstimate)
                        }

                else
                    Nothing

            _ ->
                Nothing
        , case ( b24Cfg, srn ) of
            ( Just _, Just s ) ->
                Just (hist "v24" s.id "battery_voltage" hour (5 * minute) GotV24)

            _ ->
                Nothing
        , fel
            |> Maybe.map
                (\f ->
                    { key = "analysis:" ++ f.id
                    , every = 30 * minute
                    , cmd =
                        Api.getJson
                            ("/api/devices/"
                                ++ f.id
                                ++ "/solar-analysis?"
                                ++ (case model.replayAt of
                                        Just at ->
                                            "from=" ++ LocalTime.dateStr zone (at - 6 * 24 * hour) ++ "&to=" ++ LocalTime.dateStr zone at

                                        Nothing ->
                                            "days=7"
                                   )
                            )
                            Storage.analysisDecoder
                            (Polled << GotAnalysis)
                    }
                )
        , eco |> Maybe.map (\e -> hist "net" e.id "output_power" (48 * hour) (30 * minute) GotNet)
        , srn |> Maybe.map (\s -> hist "srnePv" s.id "pv_power" (48 * hour) (30 * minute) GotSrnePv)
        , Just { key = "forecast", every = 30 * minute, cmd = Api.getJson "/api/forecast/solar" Storage.forecastDecoder (Polled << GotForecast) }

        -- Learned from the main bank's BMS: live view only (the model is today's).
        , Storage.mainBankDeviceFor shared.devices
            |> Maybe.andThen (\bd -> if model.replayAt == Nothing then Just { key = bd.id ++ ":energy-forecast", every = 10 * minute, cmd = Api.getJson "/api/energy-forecast" Forecast.decoder (Polled << GotEnergyForecast) } else Nothing)
        ]
        ++ (case fel of
                Just f ->
                    sparkIdx
                        |> List.map
                            (\n ->
                                { key = "spark:" ++ f.id ++ ":" ++ String.fromInt n
                                , every = 5 * minute
                                , cmd = Api.getJson (historyUrl f.id ("inverter_stage_temperature_" ++ String.fromInt n) (now - 24 * hour) now 2000) Storage.rowsDecoder (Polled << GotSpark n)
                                }
                            )

                Nothing ->
                    []
           )


runPolls : Shared -> Model -> ( Model, Cmd Msg )
runPolls shared model =
    let
        wall =
            shared.now

        due =
            pollSpecs shared model
                |> List.filter
                    (\s ->
                        case Dict.get s.key model.polls of
                            Just last ->
                                wall - last >= s.every

                            Nothing ->
                                True
                    )
    in
    ( { model | polls = List.foldl (\s acc -> Dict.insert s.key wall acc) model.polls due }
    , Cmd.batch (List.map .cmd due)
    )



-- Update


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        Tick p ->
            let
                wall =
                    Time.posixToMillis p

                ( m1, pollCmd ) =
                    runPolls { shared | now = wall } model

                photoDue =
                    wall - model.photoChecked >= 10 * 60000

                firstRun =
                    shared.devicesLoaded && model.replayAt == Nothing && not model.sentFirstRun && List.isEmpty (List.filter (\d -> d.kind /= "virtual" && d.kind /= "server") shared.devices)
            in
            ( { m1
                | devicesUi = Devices.cleanup shared.devices shared.readings m1.devicesUi
                , photoChecked =
                    if photoDue then
                        wall

                    else
                        m1.photoChecked
                , sentFirstRun = m1.sentFirstRun || firstRun
              }
            , Cmd.batch
                [ pollCmd
                , if photoDue then
                    checkPhoto

                  else
                    Cmd.none
                ]
            , if firstRun then
                [ Shared.ReplaceUrl "/getting-started" ]

              else
                []
            )

        ZoneLoaded z ->
            ( { model | zone = Just z }, Cmd.none, [] )

        ReplayLoaded (Ok r) ->
            ( { model | replayReadings = Just r }, Cmd.none, [] )

        ReplayLoaded (Err _) ->
            ( model, Cmd.none, [] )

        Polled res ->
            ( case res of
                GotEstimate (Ok e) ->
                    { model | estimate = Just e }

                GotV24 (Ok r) ->
                    { model | v24Hist = Just r }

                GotAnalysis (Ok a) ->
                    { model | analysis = Just a }

                GotNet (Ok r) ->
                    { model | netHist = Just r }

                GotSrnePv (Ok r) ->
                    { model | srnePvHist = Just r }

                GotForecast (Ok f) ->
                    { model | forecast = Just f }

                GotEnergyForecast (Ok f) ->
                    { model | energyForecast = Just f }

                GotSpark n (Ok r) ->
                    { model | sparks = Dict.insert n r model.sparks }

                GotSpark n (Err _) ->
                    { model | sparks = Dict.insert n [] model.sparks }

                _ ->
                    -- keep the last good value
                    model
            , Cmd.none
            , []
            )

        PhotoAnswer (Ok next) ->
            if next == model.photoKnown then
                ( model, Cmd.none, [] )

            else
                case next of
                    Nothing ->
                        ( { model | photoKnown = Nothing, photoLoading = Nothing, photo = Nothing }, Cmd.none, [] )

                    Just url ->
                        ( { model | photoKnown = Just url, photoLoading = Just url }, Cmd.none, [] )

        PhotoAnswer (Err _) ->
            ( model, Cmd.none, [] )

        PhotoLoaded url ->
            if model.photoKnown == Just url then
                ( { model | photo = Just url, photoLoading = Nothing }, Cmd.none, [] )

            else
                ( model, Cmd.none, [] )

        PhotoFailed url ->
            if model.photoKnown == Just url then
                ( { model | photo = Nothing, photoLoading = Nothing }, Cmd.none, [] )

            else
                ( model, Cmd.none, [] )

        Visibility Browser.Events.Visible ->
            ( model, checkPhoto, [] )

        Visibility Browser.Events.Hidden ->
            ( model, Cmd.none, [] )

        ToggleWhatIf ->
            ( { model | whatIfOn = not model.whatIfOn, overrides = Dict.empty }, Cmd.none, [] )

        SetOverride key val ->
            ( { model
                | overrides =
                    case val of
                        Nothing ->
                            Dict.remove key model.overrides

                        Just v ->
                            Dict.insert key (max 0 (min 100 v)) model.overrides
              }
            , Cmd.none
            , []
            )

        OpenControl kind ->
            case model.control of
                Just c ->
                    if c.kind == kind then
                        ( { model | control = Nothing }, Cmd.none, [] )

                    else
                        openControl shared kind model

                Nothing ->
                    openControl shared kind model

        ControlMsg sub ->
            case model.control of
                Just c ->
                    let
                        ( c2, cmd, close ) =
                            Controls.update shared sub c
                    in
                    ( { model
                        | control =
                            if close then
                                Nothing

                            else
                                Just c2
                      }
                    , Cmd.map ControlMsg cmd
                    , []
                    )

                Nothing ->
                    ( model, Cmd.none, [] )

        OpenBank "main" ->
            ( { model | bankOpen = Just "main" }, Cmd.none, [] )

        OpenBank key ->
            -- The History chart opens on the bank's own battery power.
            case shared.devices |> List.filter (\d -> d.kind == "battery_bank" && d.enabled) |> List.head of
                Just bank ->
                    let
                        ( h, cmd ) =
                            bankHistoryFor shared bank.id
                    in
                    ( { model | bankOpen = Just key, bankHistory = h }, cmd, [] )

                Nothing ->
                    ( { model | bankOpen = Just key }, Cmd.none, [] )

        BankHistoryShow id ->
            let
                ( h, cmd ) =
                    bankHistoryFor shared id
            in
            ( { model | bankHistory = h }, cmd, [] )

        BankHistoryMsg sub ->
            case model.bankHistory of
                Just h ->
                    let
                        ( h2, cmd ) =
                            DH.update shared sub h
                    in
                    ( { model | bankHistory = Just h2 }, Cmd.map BankHistoryMsg cmd, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        CloseBank ->
            ( { model | bankOpen = Nothing, bankHistory = Nothing }, Cmd.none, [] )

        DevicesMsg sub ->
            let
                ( d2, cmd ) =
                    Devices.update shared sub model.devicesUi
            in
            ( { model | devicesUi = d2 }, Cmd.map DevicesMsg cmd, [] )

        NoOp ->
            ( model, Cmd.none, [] )


openControl : Shared -> Controls.Kind -> Model -> ( Model, Cmd Msg, List Effect )
openControl shared kind model =
    let
        m =
            FM.build (readingsOf shared model) shared.devices (nowOf shared model)

        id =
            case kind of
                Controls.SrneKind ->
                    m.srne.node.id

                Controls.EcoKind ->
                    m.ecoflow.node.id

                Controls.FelicityKind ->
                    -- The popover switches the 24 V plug; "" = no plug (only the inverter's numbers).
                    if m.felicity.node.id /= Nothing || m.plug24.node.id /= Nothing then
                        Just (Maybe.withDefault "" m.plug24.node.id)

                    else
                        Nothing
    in
    case id of
        Just deviceId ->
            let
                ( c, cmd ) =
                    Controls.init kind deviceId False
            in
            ( { model | control = Just c }, Cmd.map ControlMsg cmd, [] )

        Nothing ->
            ( model, Cmd.none, [] )


bankHistoryFor : Shared -> String -> ( Maybe DH.Model, Cmd Msg )
bankHistoryFor shared id =
    let
        metrics =
            DH.metricsOf (Dict.get id shared.readings |> Maybe.withDefault Dict.empty)
    in
    if List.isEmpty metrics then
        ( Nothing, Cmd.none )

    else
        DH.init shared id metrics (Just "battery_power") |> Tuple.mapBoth Just (Cmd.map BankHistoryMsg)


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions shared model =
    Sub.batch
        [ Time.every 1000 Tick
        , Browser.Events.onVisibilityChange Visibility
        , case model.control of
            Just c ->
                Sub.map ControlMsg (Controls.subscriptions c)

            Nothing ->
                Sub.none
        , if model.bankOpen /= Nothing then
            Browser.Events.onKeyDown
                (D.field "key" D.string
                    |> D.andThen
                        (\k ->
                            if k == "Escape" then
                                D.succeed CloseBank

                            else
                                D.fail "other"
                        )
                )

          else
            Sub.none
        , Sub.map DevicesMsg (Devices.subscriptions shared.devices model.devicesUi)
        ]



-- View helpers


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


ofCap : Maybe BankView -> String
ofCap b =
    case b of
        Just v ->
            Fmt.toFixed 1 (v.storedWh / 1000) ++ " / " ++ Fmt.kwh v.capacityWh

        Nothing ->
            ""


batteryWords : T -> BatteryState -> Float -> String
batteryWords t s w =
    case s of
        Charging ->
            t "energyflow.battery.charging" [ ( "w", Fmt.watts (abs w) ) ]

        Discharging ->
            t "energyflow.battery.discharging" [ ( "w", Fmt.watts (abs w) ) ]

        Idle ->
            t "energyflow.battery.resting" []


srcWords : T -> String -> Time.Zone -> BankView -> Int -> String
srcWords t locale zone b now =
    case b.socSource of
        Storage.WhatIf ->
            t "energyflow.src.whatif" []

        Storage.Coulomb ->
            case b.counted |> Maybe.andThen .anchor of
                Just a ->
                    let
                        anchor =
                            case a.kind of
                                "full" ->
                                    t "energyflow.anchor.full" [ ( "v", Fmt.jsNum a.voltage ) ]

                                "manual" ->
                                    t "energyflow.anchor.manual" [ ( "soc", String.fromInt (round a.socPct) ) ]

                                _ ->
                                    t "energyflow.anchor.low" [ ( "v", Fmt.jsNum a.voltage ), ( "soc", String.fromInt (round a.socPct) ) ]
                    in
                    t "energyflow.src.countedSince" [ ( "anchor", anchor ), ( "when", Sentence.when t locale zone a.timestamp now ) ]

                Nothing ->
                    t "energyflow.src.counted" []

        Storage.VoltageMap ->
            if b.noAnchor then
                t "energyflow.src.noAnchor" []

            else
                t "energyflow.src.voltage" []

        src ->
            case ( src, b.bms ) of
                ( Storage.Bms, Just bms ) ->
                    if bms.measured then
                        if bms.state == Storage.Held then
                            t "energyflow.src.bmsMeasuredHeld" [ ( "n", String.fromInt bms.total ), ( "ago", Fmt.fmtAgo (now - Maybe.withDefault now bms.updatedAt) ) ]

                        else
                            t "energyflow.src.bmsMeasured" [ ( "n", String.fromInt bms.total ) ]

                    else
                    let
                        vars =
                            [ ( "n", String.fromInt bms.reporting ), ( "total", String.fromInt bms.total ), ( "ago", Fmt.fmtAgo (now - Maybe.withDefault now bms.updatedAt) ) ]
                    in
                    if bms.state == Storage.Held then
                        t "energyflow.src.bmsHeld" vars

                    else
                        t "energyflow.src.bms" vars

                ( Storage.BmsLast, Just bms ) ->
                    -- Silent for over an hour: the last value the batteries gave, never a voltage guess.
                    let
                        ago =
                            [ ( "ago", Fmt.fmtAgo (now - Maybe.withDefault now bms.updatedAt) ) ]
                    in
                    if bms.measured then
                        t "energyflow.src.bmsMeasuredLast" ago

                    else
                        t "energyflow.src.bmsLast" ago

                ( _, Just bms ) ->
                    case bms.updatedAt of
                        Just u ->
                            if bms.measured then
                                t "energyflow.src.bmsMeasuredSilent" [ ( "ago", Fmt.fmtAgo (now - u) ) ]

                            else
                                t "energyflow.src.bmsSilent" [ ( "ago", Fmt.fmtAgo (now - u) ) ]

                        Nothing ->
                            if bms.measured then
                                t "energyflow.src.bmsMeasuredNever" []

                            else
                                t "energyflow.src.bmsNever" []

                _ ->
                    t "energyflow.src.device" []


bankRow : T -> String -> Time.Zone -> Model -> BankView -> String -> Maybe Float -> Maybe Float -> Bool -> Int -> Html Msg
bankRow t locale zone model b name bmsPct controllerPct canOpen now =
    let
        overridden =
            b.socSource == Storage.WhatIf

        sliderValue =
            round
                (case Dict.get b.key model.overrides of
                    Just o ->
                        o

                    Nothing ->
                        Maybe.withDefault 0 b.liveSocPct
                )
    in
    li
        [ class
            ("efs-bank "
                ++ (if overridden then
                        "is-whatif"

                    else
                        ""
                   )
            )
        , testid ("efs-bank-" ++ b.key)
        ]
        ([ i [ style "background" (bankColor b.key) ] []
         , div [] [ Html.b [] [ text name ], small [] [ text b.description ] ]
         , div [ class "efs-bank-nums" ]
            [ Html.b [ testid ("efs-bank-" ++ b.key ++ "-stored") ] [ text (Fmt.kwh b.storedWh) ]
            , small []
                ([ text (t "energyflow.of" [] ++ " ")
                , span [ testid ("efs-bank-" ++ b.key ++ "-capacity") ] [ text (Fmt.kwh b.capacityWh) ]
                , text " · "
                , span
                    (testid ("efs-bank-" ++ b.key ++ "-pct")
                        :: (if b.socSource == Storage.BmsLast then
                                [ class "efs-stale" ]

                            else
                                []
                           )
                    )
                    [ text (pct b.socPct) ]
                ]
                    -- The voltage the batteries' BMS reads, next to its %, so both can be checked against the packs' screens.
                    ++ (case ( b.liveSocSource == Storage.Bms, b.bms |> Maybe.andThen .voltageV ) of
                            ( True, Just volts ) ->
                                [ text " · ", span [ testid ("efs-bank-" ++ b.key ++ "-voltage") ] [ text (Fmt.toFixed 2 volts ++ " V") ] ]

                            _ ->
                                []
                       )
                )
            ]
         , div [ class "efs-bank-meta" ]
            (List.filterMap identity
                [ Just
                    (small [ class "efs-src", testid ("efs-bank-" ++ b.key ++ "-src") ]
                        [ text
                            (srcWords t locale zone b now
                                ++ (if overridden then
                                        " · " ++ t "energyflow.whatif.live" [ ( "soc", pct b.liveSocPct ) ]

                                    else
                                        ""
                                   )
                            )
                        ]
                    )
                , case ( bmsPct, b.socPct ) of
                    ( Just bp, Just sp ) ->
                        if abs (bp - sp) >= 5 then
                            Just (small [ class "efs-bms", testid ("efs-bank-" ++ b.key ++ "-bms") ] [ text (t "energyflow.bmsReports" [ ( "soc", String.fromInt (round bp) ) ]) ])

                        else
                            Nothing

                    _ ->
                        Nothing
                , case ( b.liveSocSource == Storage.Bms, controllerPct, b.liveSocPct ) of
                    ( True, Just cp, Just lp ) ->
                        if abs (cp - lp) >= 5 then
                            Just (small [ class "efs-bms", testid ("efs-bank-" ++ b.key ++ "-controller") ] [ text (t "energyflow.controllerReports" [ ( "soc", String.fromInt (round cp) ) ]) ])

                        else
                            Nothing

                    _ ->
                        Nothing
                , if canOpen then
                    Just (button [ type_ "button", class "efs-bank-open", testid ("efs-bank-" ++ b.key ++ "-open"), onClick (OpenBank b.key) ] [ text (t "energyflow.bank.open" [] ++ " ›") ])

                  else
                    Nothing
                ]
            )
         ]
            ++ (if model.whatIfOn then
                    [ div [ class "efs-whatif-row", testid ("efs-whatif-" ++ b.key) ]
                        ([ input
                            [ type_ "range"
                            , Html.Attributes.min "0"
                            , Html.Attributes.max "100"
                            , Html.Attributes.step "1"
                            , value (String.fromInt sliderValue)
                            , attribute "aria-label" (name ++ " %")
                            , testid ("efs-whatif-" ++ b.key ++ "-range")
                            , style "accent-color" (bankColor b.key)
                            , onInput (\s -> SetOverride b.key (String.toFloat s))
                            ]
                            []
                         , label [ class "efs-whatif-num" ]
                            [ input
                                [ type_ "number"
                                , Html.Attributes.min "0"
                                , Html.Attributes.max "100"
                                , Html.Attributes.step "1"
                                , value (String.fromInt sliderValue)
                                , attribute "aria-label" (name ++ " % (number)")
                                , testid ("efs-whatif-" ++ b.key ++ "-num")
                                , onInput
                                    (\s ->
                                        case String.toFloat (String.trim s) of
                                            Just v ->
                                                SetOverride b.key (Just v)

                                            Nothing ->
                                                NoOp
                                    )
                                ]
                                []
                            , span [] [ text "%" ]
                            ]
                         ]
                            ++ (if overridden then
                                    [ button [ type_ "button", class "efs-whatif-undo", testid ("efs-whatif-" ++ b.key ++ "-undo"), Html.Attributes.title (t "energyflow.whatif.undo" []), onClick (SetOverride b.key Nothing) ] [ text "↺" ] ]

                                else
                                    []
                               )
                        )
                    ]

                else
                    []
               )
        )


runtimeCards : T -> String -> Time.Zone -> StorageRuntime -> Int -> Html Msg
runtimeCards t locale zone s now =
    let
        -- From the batteries' BMS (needs no history): its rate replaces the inverter-output line.
        bms =
            List.filterMap identity [ Maybe.map2 (\r mb -> Forecast.bmsRateLine t r mb.cutoffPct) s.bmsRate s.banks.main, Maybe.map (Forecast.forecastCheck t) s.flow ]

        loading cls =
            div [ class cls, testid "efs-runtime-loading" ] [ text (t "energyflow.runtime.loading" []) ]
    in
    case Sentence.runtimeWords t locale zone s now of
        Nothing ->
            if List.isEmpty bms then loading "efs-muted" else div [ class "efs-runtime" ] (loading "efs-muted efs-current" :: bms)

        Just w ->
            let
                card id icon lbl ans =
                    div
                        [ class
                            ("efs-rt "
                                ++ (if ans.ok then
                                        "is-ok"

                                    else
                                        "is-warn"
                                   )
                            )
                        , testid id
                        ]
                        [ label [] [ text (icon ++ " " ++ lbl) ]
                        , Html.b [] [ text ans.big ]
                        , small [] [ text ans.small ]
                        ]
            in
            div [ class "efs-runtime" ]
                (List.take (if s.bmsRate == Nothing then 3 else 2)
                [ card "efs-runtime-house" "🏠" (t "energyflow.house" []) w.house
                , card "efs-runtime-network" "📡" (t "energyflow.network" []) w.network
                , p [ class "efs-muted efs-current", testid "efs-current-draw" ]
                    [ text
                        (case s.currentDraw.houseOutInMs of
                            Just ms ->
                                t "energyflow.runtime.currentDraw" [ ( "w", Fmt.watts s.currentDraw.mainW ), ( "d", Fmt.fmtDuration ms ) ]

                            Nothing ->
                                t "energyflow.runtime.idleDraw" []
                        )
                    ]
                ]
                    ++ bms
                )


timeline : T -> String -> Time.Zone -> SimResult -> Maybe Int -> Float -> Int -> Svg Msg
timeline t locale zone sim forecastUntil totalWh now =
    let
        w =
            520

        h =
            190

        padL =
            34

        padR =
            10

        padT =
            14

        padB =
            26

        pts =
            sim.points

        t0 =
            List.head pts |> Maybe.map .t |> Maybe.withDefault now

        t1 =
            List.reverse pts |> List.head |> Maybe.map .t |> Maybe.withDefault now

        spanMs =
            max 1 (t1 - t0)

        sx ts =
            padL + (toFloat (ts - t0) / toFloat spanMs) * (w - padL - padR)

        sy wh =
            h - padB - (wh / max 1 totalWh) * (h - padT - padB)

        maxSolar =
            List.foldl (\pt acc -> max acc pt.mainSolarW) 1000 pts

        syS v =
            h - padB - (v / maxSolar) * (h - padT - padB) * 0.6

        f1 x =
            Fmt.toFixed 1 x

        fs =
            String.fromFloat

        moveOrLine idx =
            if idx == 0 then
                "M"

            else
                "L"

        area lo hi =
            (List.indexedMap (\idx pt -> moveOrLine idx ++ f1 (sx pt.t) ++ "," ++ f1 (sy (hi pt))) pts |> String.concat)
                ++ (List.reverse pts |> List.map (\pt -> "L" ++ f1 (sx pt.t) ++ "," ++ f1 (sy (lo pt))) |> String.concat)
                ++ "Z"

        solarPath =
            (List.indexedMap (\idx pt -> moveOrLine idx ++ f1 (sx pt.t) ++ "," ++ f1 (syS pt.mainSolarW)) pts |> String.concat)
                ++ ("L" ++ fs (sx t1) ++ "," ++ fs (syS 0) ++ "L" ++ fs (sx t0) ++ "," ++ fs (syS 0) ++ "Z")

        nights =
            let
                ( acc, open ) =
                    List.foldl
                        (\pt ( list, start ) ->
                            case start of
                                Nothing ->
                                    if pt.mainSolarW <= 1 then
                                        ( list, Just pt.t )

                                    else
                                        ( list, Nothing )

                                Just s ->
                                    if pt.mainSolarW > 1 then
                                        ( ( s, pt.t ) :: list, Nothing )

                                    else
                                        ( list, Just s )
                        )
                        ( [], Nothing )
                        pts
            in
            List.reverse
                (case open of
                    Just s ->
                        ( s, t1 ) :: acc

                    Nothing ->
                        acc
                )

        midnights =
            let
                go ts acc =
                    if ts < t1 && List.length acc < 10 then
                        go (LocalTime.nextMidnight zone (ts + 3600000)) (ts :: acc)

                    else
                        List.reverse acc
            in
            go (LocalTime.nextMidnight zone t0) []

        fullY =
            case sim.mainFullAt of
                Just fa ->
                    sy (find (\pt -> pt.t >= fa) pts |> Maybe.map .mainWh |> Maybe.withDefault 0)

                Nothing ->
                    0

        ticks =
            [ 0, 10000, 20000 ] |> List.filter (\x -> x <= totalWh)
    in
    Svg.svg [ SA.class "efs-timeline", SA.viewBox ("0 0 " ++ fs w ++ " " ++ fs h), attribute "role" "img", attribute "aria-label" (t "energyflow.timeline.aria" []), testid "efs-timeline" ]
        (List.map (\( a, bb ) -> Svg.rect [ SA.x (fs (sx a)), SA.y (fs padT), SA.width (fs (sx bb - sx a)), SA.height (fs (h - padT - padB)), SA.class "efs-night" ] []) nights
            ++ (case forecastUntil of
                    Just fu ->
                        if fu < t1 then
                            [ Svg.g []
                                [ Svg.rect [ SA.x (fs (sx (max t0 fu))), SA.y (fs padT), SA.width (fs (sx t1 - sx (max t0 fu))), SA.height (fs (h - padT - padB)), SA.class "efs-typical" ] []
                                , Svg.text_ [ SA.x (fs (sx t1 - 4)), SA.y (fs (padT + 12)), SA.textAnchor "end", SA.class "efs-axis" ] [ Svg.text (t "energyflow.timeline.typical" []) ]
                                ]
                            ]

                        else
                            []

                    Nothing ->
                        []
               )
            ++ [ Svg.path [ SA.d solarPath, SA.class "efs-solar" ] []
               , Svg.path [ SA.d (area (\_ -> 0) .mainWh), SA.fill (bankColor "main"), SA.opacity "0.85" ] []
               , Svg.path [ SA.d (area .mainWh (\pt -> pt.mainWh + pt.b24Wh)), SA.fill (bankColor "b24"), SA.opacity "0.85" ] []
               , Svg.path [ SA.d (area (\pt -> pt.mainWh + pt.b24Wh) (\pt -> pt.mainWh + pt.b24Wh + pt.ecoWh)), SA.fill (bankColor "eco"), SA.opacity "0.85" ] []
               ]
            ++ List.map
                (\wh ->
                    Svg.g []
                        [ Svg.line [ SA.x1 (fs padL), SA.x2 (fs (w - padR)), SA.y1 (fs (sy wh)), SA.y2 (fs (sy wh)), SA.class "efs-grid" ] []
                        , Svg.text_ [ SA.x (fs (padL - 4)), SA.y (fs (sy wh + 4)), SA.textAnchor "end", SA.class "efs-axis" ] [ Svg.text (Fmt.jsNum (wh / 1000)) ]
                        ]
                )
                ticks
            ++ [ Svg.text_ [ SA.x (fs (padL - 4)), SA.y (fs (padT + 2)), SA.textAnchor "end", SA.class "efs-axis" ] [ Svg.text "kWh" ] ]
            ++ List.map (\ts -> Svg.text_ [ SA.x (fs (sx ts)), SA.y (fs (h - 8)), SA.textAnchor "middle", SA.class "efs-axis" ] [ Svg.text (LocalTime.weekdayShort locale zone ts) ]) midnights
            ++ [ Svg.line [ SA.x1 (fs (sx now)), SA.x2 (fs (sx now)), SA.y1 (fs (padT - 4)), SA.y2 (fs (h - padB)), SA.class "efs-now", testid "efs-now" ] [] ]
            ++ (case sim.houseOutAt of
                    Just out ->
                        if out <= t1 then
                            [ Svg.g [ testid "efs-marker-house-out" ]
                                [ Svg.circle [ SA.cx (fs (sx out)), SA.cy (fs (sy 0 - 4)), SA.r "6", SA.class "efs-mark-out" ] []
                                , Svg.text_ [ SA.x (fs (sx out)), SA.y (fs (sy 0 - 14)), SA.textAnchor "middle", SA.class "efs-mark-text" ] [ Svg.text (t "energyflow.timeline.houseOut" []) ]
                                ]
                            ]

                        else
                            []

                    Nothing ->
                        []
               )
            ++ (case sim.mainFullAt of
                    Just fa ->
                        [ Svg.g [ testid "efs-marker-full" ]
                            [ Svg.circle [ SA.cx (fs (sx fa)), SA.cy (fs fullY), SA.r "6", SA.class "efs-mark-full" ] []
                            , Svg.text_ [ SA.x (fs (sx fa)), SA.y (fs (fullY - 10)), SA.textAnchor "middle", SA.class "efs-mark-text" ] [ Svg.text (t "energyflow.timeline.full" []) ]
                            ]
                        ]

                    Nothing ->
                        []
               )
        )


storagePanel : Model -> T -> String -> Time.Zone -> StorageRuntime -> Int -> (String -> Bool) -> Html Msg -> Html Msg
storagePanel model t locale zone s now canOpenBank inverter =
    let
        banks =
            Storage.bankList s.banks

        names key =
            case key of
                "main" ->
                    t "energyflow.bank.main" []

                "b24" ->
                    t "energyflow.bank.b24" []

                _ ->
                    "EcoFlow"

        onOff on =
            if on then
                "true"

            else
                "false"
    in
    if List.isEmpty banks then
        aside [ class "efs-panel" ] [ section [ class "efs-card efs-muted", testid "efs-not-configured" ] [ text (t "energyflow.notConfigured" []) ], inverter ]

    else
        aside [ class "efs-panel", testid "efs-panel" ]
            [ section
                [ class
                    ("efs-card "
                        ++ (if model.whatIfOn then
                                "is-whatif"

                            else
                                ""
                           )
                    )
                , testid "efs-stored-card"
                ]
                ([ div [ class "efs-card-head" ]
                    [ label [ class "efs-kicker" ] [ text (t "energyflow.stored" []) ]
                    , button
                        [ type_ "button"
                        , class
                            ("efs-whatif-toggle "
                                ++ (if model.whatIfOn then
                                        "is-on"

                                    else
                                        ""
                                   )
                            )
                        , testid "efs-whatif-toggle"
                        , attribute "aria-pressed" (onOff model.whatIfOn)
                        , onClick ToggleWhatIf
                        ]
                        [ text
                            (if model.whatIfOn then
                                t "energyflow.whatif.backToLive" []

                             else
                                t "energyflow.whatif.toggle" []
                            )
                        ]
                    ]
                 ]
                    ++ (if model.whatIfOn then
                            [ p [ class "efs-whatif-banner", testid "efs-whatif-banner" ] [ Html.b [] [ text (t "energyflow.whatif.title" []) ], text (" " ++ t "energyflow.whatif.hint" []) ] ]

                        else
                            []
                       )
                    ++ [ div [ class "efs-total" ]
                            [ Html.b [ testid "efs-total-stored" ] [ text (Fmt.kwh s.totalStoredWh) ]
                            , span []
                                [ text (t "energyflow.of" [] ++ " ")
                                , span [ testid "efs-total-capacity" ] [ text (Fmt.kwh s.totalCapacityWh) ]
                                , text " · "
                                , span [ testid "efs-total-pct" ] [ text (String.fromInt (round s.totalPct) ++ "%") ]
                                ]
                            ]
                       , div [ class "efs-bar", testid "efs-bar" ]
                            (List.map
                                (\bk ->
                                    div [ class "efs-seg", style "flex-grow" (String.fromFloat bk.capacityWh), testid ("efs-seg-" ++ bk.key) ]
                                        [ div [ class "efs-seg-track" ]
                                            [ div [ class "efs-seg-fill", style "width" (String.fromFloat (max 0 (min 100 (Maybe.withDefault 0 bk.socPct))) ++ "%"), style "background" (bankColor bk.key) ] []
                                            , div [ class "efs-seg-reserve", style "width" (String.fromFloat bk.cutoffPct ++ "%") ] []
                                            ]
                                        ]
                                )
                                banks
                            )
                       , ul [ class "efs-banks" ]
                            (List.map
                                (\bk ->
                                    bankRow t
                                        locale
                                        zone
                                        model
                                        bk
                                        (names bk.key)
                                        (if bk.key == "main" then
                                            s.bmsSoc

                                         else
                                            Nothing
                                        )
                                        (if bk.key == "b24" then
                                            s.controllerSoc

                                         else
                                            Nothing
                                        )
                                        (canOpenBank bk.key)
                                        now
                                )
                                banks
                            )
                       , p [ class "efs-muted efs-note" ]
                            [ text (t "energyflow.reserveNote" [ ( "cutoffs", banks |> List.map (\bk -> Fmt.jsNum bk.cutoffPct ++ "%") |> String.join " / " ) ] ++ " ")
                            , text (t "energyflow.usableNow" [] ++ " ")
                            , Html.b [ testid "efs-total-usable" ] [ text (Fmt.kwh s.totalUsableWh) ]
                            , text "."
                            ]
                       ]
                )
            , section [ class "efs-card" ]
                ([ label [ class "efs-kicker" ] [ text (t "energyflow.howLong" []) ]
                 , runtimeCards t locale zone s now
                 ]
                    ++ (case s.sim of
                            Just sim ->
                                [ timeline t locale zone sim s.forecastUntil s.totalCapacityWh now ]

                            Nothing ->
                                []
                       )
                    ++ [ div [ class "efs-legend" ]
                            (List.map (\bk -> span [] [ i [ style "background" (bankColor bk.key) ] [], text (names bk.key) ]) banks
                                ++ [ span [] [ i [ class "efs-legend-solar" ] [], text (t "energyflow.legend.forecast" []) ] ]
                            )
                       , p [ class "efs-muted efs-note", testid "efs-assumptions" ]
                            [ text
                                (t "energyflow.assumptions"
                                    [ ( "kwh", s.avgDailyUseKwh |> Maybe.map (Fmt.toFixed 1) |> Maybe.withDefault "—" )
                                    , ( "until", s.forecastUntil |> Maybe.map (LocalTime.weekdayLong locale zone) |> Maybe.withDefault "—" )
                                    ]
                                )
                            ]
                       ]
                )
            , inverter
            ]



-- Inverter card


stageWarm : Float
stageWarm =
    55


stageHot : Float
stageHot =
    64


stageLevel : Float -> String
stageLevel c =
    if c >= stageHot then
        "hot"

    else if c >= stageWarm then
        "warm"

    else
        "normal"


inverterCard : T -> Model -> Maybe String -> Readings -> Int -> Html Msg
inverterCard t model deviceId latest now =
    case deviceId |> Maybe.andThen (\id -> Dict.get id latest) of
        Nothing ->
            text ""

        Just r ->
            let
                v m =
                    Dict.get m r |> Maybe.map .value

                n_ n =
                    String.fromInt n

                indexes =
                    [ 1, 2, 3, 4 ] |> List.filter (\n -> v ("inverter_stage_temperature_" ++ n_ n) /= Nothing || v ("inverter_temperature_" ++ n_ n) /= Nothing)
            in
            if List.isEmpty indexes then
                text ""

            else
                section [ class "efs-card efi-card", testid "efi-card" ]
                    [ label [ class "efs-kicker" ] [ text (t "energyflow.inverters.title" []) ]
                    , ul [ class "efi-rows" ]
                        (List.map
                            (\n ->
                                let
                                    stage =
                                        v ("inverter_stage_temperature_" ++ n_ n)

                                    level =
                                        stage |> Maybe.map stageLevel |> Maybe.withDefault "normal"
                                in
                                li [ class "efi-row", testid ("efi-row-" ++ n_ n) ]
                                    [ div [ class "efi-name" ] [ text (t "energyflow.inverters.name" [ ( "n", n_ n ) ]) ]
                                    , div [ class "efi-main" ]
                                        [ div []
                                            [ Html.b [ class ("efi-temp is-" ++ level), testid ("efi-stage-" ++ n_ n), attribute "data-level" level ]
                                                [ text (stage |> Maybe.map (\s -> String.fromInt (round s) ++ "°C") |> Maybe.withDefault "—") ]
                                            , span [ class "efi-sub" ] [ text (t "energyflow.inverters.stage" []) ]
                                            ]
                                        , sparkline (Dict.get n model.sparks |> Maybe.withDefault []) now ("efi-spark-" ++ n_ n)
                                        ]
                                    , div [ class "efi-meta", testid ("efi-meta-" ++ n_ n) ]
                                        (List.filterMap identity
                                            [ v ("inverter_temperature_" ++ n_ n) |> Maybe.map (\x -> span [] [ text (t "energyflow.inverters.internal" [] ++ " " ++ String.fromInt (round x) ++ "°C") ])
                                            , v ("load_percent_" ++ n_ n) |> Maybe.map (\x -> span [] [ text (t "energyflow.inverters.load" [] ++ " " ++ String.fromInt (round x) ++ "%") ])
                                            , v ("battery_current_" ++ n_ n)
                                                |> Maybe.map
                                                    (\x ->
                                                        span []
                                                            [ text
                                                                (t "energyflow.inverters.battery" []
                                                                    ++ " "
                                                                    ++ (if x > 0 then
                                                                            "+"

                                                                        else
                                                                            ""
                                                                       )
                                                                    ++ String.fromInt (round x)
                                                                    ++ " A"
                                                                )
                                                            ]
                                                    )
                                            ]
                                        )
                                    ]
                            )
                            indexes
                        )
                    , p [ class "efs-muted efs-note" ] [ text (t "energyflow.inverters.note" [ ( "warm", Fmt.jsNum stageWarm ), ( "hot", Fmt.jsNum stageHot ) ]) ]
                    ]


sparkline : List Storage.Row -> Int -> String -> Html Msg
sparkline rows now tid =
    let
        day =
            24 * 3600000

        pts =
            List.sortBy .timestamp rows
    in
    if List.length pts < 2 then
        Svg.svg [ SA.class "efi-spark", testid tid, SA.viewBox "0 0 120 28", attribute "aria-hidden" "true" ] []

    else
        let
            lo =
                List.foldl (\pt acc -> min acc pt.value) 20 pts

            hi =
                List.foldl (\pt acc -> max acc pt.value) (stageHot + 2) pts

            range =
                if hi - lo == 0 then
                    1

                else
                    hi - lo

            x ts =
                (toFloat (ts - (now - day)) / toFloat day) * 120

            y val =
                26 - ((val - lo) / range) * 24

            d =
                pts
                    |> List.indexedMap
                        (\idx pt ->
                            (if idx == 0 then
                                "M"

                             else
                                "L"
                            )
                                ++ Fmt.toFixed 1 (x pt.timestamp)
                                ++ ","
                                ++ Fmt.toFixed 1 (y pt.value)
                        )
                    |> String.join " "
        in
        Svg.svg [ SA.class "efi-spark", testid tid, SA.viewBox "0 0 120 28", attribute "aria-label" "24 h" ]
            [ Svg.line [ SA.x1 "0", SA.x2 "120", SA.y1 (String.fromFloat (y stageHot)), SA.y2 (String.fromFloat (y stageHot)), SA.class "efi-spark-limit" ] []
            , Svg.path [ SA.d d, SA.class "efi-spark-line" ] []
            ]



-- Scene


srneLabelAlert : T -> FlowModel -> Maybe LabelAlert
srneLabelAlert t m =
    case m.srne.health of
        Nothing ->
            Nothing

        Just h ->
            case h.state of
                Srne.Ok ->
                    Nothing

                Srne.Warning ->
                    Just
                        { level = "warning"
                        , text =
                            "⚠ "
                                ++ (case h.faults of
                                        f :: _ ->
                                            faultName t f

                                        [] ->
                                            t "energyflow.srneFault.warning" []
                                   )
                        , detail = Nothing
                        }

                st ->
                    Just
                        { level = "error"
                        , text = t ("energyflow.srneFault." ++ Srne.stateKey st) []
                        , detail =
                            case st of
                                Srne.Stuck ->
                                    Just
                                        ((if h.canRestart then
                                            t "energyflow.controls.srneRestart" []

                                          else
                                            t "energyflow.srneFault.powerCycle" []
                                         )
                                            ++ " →"
                                        )

                                Srne.WrongSystemVoltage ->
                                    Just (t "energyflow.controls.srneSettings.lock24" [] ++ " →")

                                _ ->
                                    Nothing
                        }


faultName : T -> Srne.Fault -> String
faultName t f =
    let
        key =
            "energyflow.srneFault.code." ++ f.key

        s =
            t key []
    in
    if s == key then
        t "energyflow.srneFault.code.unknown" [ ( "bit", String.fromInt f.bit ) ]

    else
        s


srneLcd : T -> FlowModel -> Maybe String
srneLcd t m =
    case m.srne.health |> Maybe.map .state of
        Just st ->
            if List.member st [ Srne.Stuck, Srne.BatteryDisconnected, Srne.FaultState, Srne.WrongSystemVoltage ] then
                Just (t ("energyflow.srneFault.lcd." ++ Srne.stateKey st) [])

            else
                Nothing

        Nothing ->
            Nothing


keyActivate : msg -> Html.Attribute msg
keyActivate msg =
    preventDefaultOn "keydown"
        (D.field "key" D.string
            |> D.andThen
                (\k ->
                    if k == "Enter" || k == " " then
                        D.succeed ( msg, True )

                    else
                        D.fail "other"
                )
        )


clickable : Controls.Kind -> String -> ( Float, Float ) -> Bool -> Svg Msg -> Svg Msg
clickable kind lbl badge alert child =
    clickableWith ("ef-open-" ++ Controls.kindName kind) kind lbl (Just badge) alert child


{-| `badge` Nothing: no gear (the 24 V plug opens the Felicity popover without its own gear). -}
clickableWith : String -> Controls.Kind -> String -> Maybe ( Float, Float ) -> Bool -> Svg Msg -> Svg Msg
clickableWith tid kind lbl badge alert child =
    Svg.g
        [ attribute "role" "button"
        , attribute "tabindex" "0"
        , attribute "aria-label" lbl
        , SA.class
            ("ef-clickable "
                ++ (if alert then
                        "is-alert"

                    else
                        ""
                   )
            )
        , attribute "data-control-trigger" ""
        , testid tid
        , onClick (OpenControl kind)
        , keyActivate (OpenControl kind)
        ]
        (child
            :: (case badge of
                    Just ( bx, by ) ->
                        [ Svg.g [ SA.transform ("translate(" ++ String.fromFloat bx ++ " " ++ String.fromFloat by ++ ")"), SA.class "ef-gear" ]
                            [ Svg.circle [ SA.r "19" ] []
                            , Svg.text_ [ SA.y "7", SA.textAnchor "middle" ]
                                [ Svg.text
                                    (if alert then
                                        "!"

                                     else
                                        "⚙"
                                    )
                                ]
                            ]
                        ]

                    Nothing ->
                        []
               )
        )


staleText : T -> Int -> FM.NodeInfo -> Maybe String
staleText t now n =
    case n.id of
        Nothing ->
            Just (t "energyflow.notAdded" [])

        Just _ ->
            if n.stale then
                case n.updatedAt of
                    Just u ->
                        Just (t "energyflow.stale" [ ( "ago", Fmt.fmtDuration (now - u) ) ])

                    Nothing ->
                        Just (t "energyflow.noData" [])

            else
                Nothing


ecoWords : T -> FlowModel -> String
ecoWords t m =
    case m.ecoflow.batteryState of
        Discharging ->
            t "energyflow.eco.discharging" []

        Charging ->
            t "energyflow.eco.charging" [ ( "w", Fmt.watts m.ecoflow.inW ) ]

        Idle ->
            t "energyflow.eco.passing" []


orMaybe : Maybe a -> Maybe a -> Maybe a
orMaybe a b =
    case a of
        Just _ ->
            a

        Nothing ->
            b


networkNames : FlowModel -> String
networkNames m =
    if List.isEmpty m.network.names then
        "Starlink"

    else
        String.join " + " m.network.names


sunSub : T -> FlowModel -> String
sunSub t m =
    if m.sunToFelicity + m.sunToSrne > FM.idleWatts then
        "Felicity " ++ Fmt.watts m.sunToFelicity ++ " · SRNE " ++ Fmt.watts m.sunToSrne

    else
        t "energyflow.label.night" []


b24Sub : T -> FlowModel -> Bool -> String
b24Sub t m disconnected =
    if disconnected then
        t "energyflow.srneFault.batteryDisconnected" []

    else if m.felicityToPlug24 > FM.idleWatts then
        t "energyflow.battery.chargingShort" []

    else
        batteryWords t m.srne.batteryState m.srneToBattery


b24Tone : FlowModel -> Bool -> String
b24Tone m disconnected =
    if disconnected then
        "tone-alert"

    else
        "tone-" ++ FM.stateName m.srne.batteryState


scene : T -> FlowModel -> StorageRuntime -> Int -> (String -> Bool) -> Svg Msg
scene t m s now canOpenBank =
    let
        sunW =
            m.sunToFelicity + m.sunToSrne

        intensity =
            min 1 (sunW / 3000)

        banks =
            s.banks

        mainSoc =
            orMaybe (banks.main |> Maybe.andThen .socPct) m.felicity.soc

        ecoSoc =
            orMaybe (banks.eco |> Maybe.andThen .socPct) m.ecoflow.soc

        b24Soc =
            orMaybe (banks.b24 |> Maybe.andThen .socPct) m.srne.soc

        srneAlert =
            srneLabelAlert t m

        srneIncident =
            Maybe.map .level srneAlert == Just "error"

        b24Disconnected =
            Maybe.map .state m.srne.health == Just Srne.BatteryDisconnected

        lbl id x y w title val =
            { x = x, y = y, w = w, title = title, value = val, sub = Nothing, extra = Nothing, tone = Nothing, testid = id, stale = Nothing, alert = Nothing }

        ecoDrawing =
            Scene.ecoflowDelta2 690 610 ecoSoc m.ecoflow.batteryState

        srneDrawing =
            Scene.srneController 1220 300 m.sunToSrne (srneLcd t m)

        bankDrawing =
            Scene.bank24 1215 650 b24Soc m.srne.batteryState

        plugLabel =
            m.plug24.name
                ++ " · "
                ++ (if m.plug24On then
                        if m.felicityToPlug24 > FM.idleWatts then
                            "ON · " ++ Fmt.watts m.felicityToPlug24

                        else
                            "ON"

                    else
                        "OFF"
                   )

        hasAlert =
            srneAlert /= Nothing
    in
    Svg.svg [ SA.class "ef-scene", SA.viewBox "0 0 1600 1080", attribute "role" "group", attribute "aria-label" (t "energyflow.scene.aria" []), testid "ef-scene" ]
        [ Scene.defs
        , Svg.rect [ SA.width "1600", SA.height "1080", SA.fill "url(#ef-sky)", SA.class "ef-sky" ] []
        , Svg.path [ SA.d "M0 960 Q 800 930 1600 960 V1080 H0Z", SA.class "ef-ground" ] []
        , Scene.sun 130 110 intensity
        , Scene.panelArray 250 100 4 2 (min 1 (m.sunToFelicity / 3000))
        , Scene.panelArray 1210 118 2 2 (min 1 (m.sunToSrne / 600))
        , Scene.cable { id = "sun-felicity", d = "M420 196 V300", watts = m.sunToFelicity, kind = Solar, reverse = False, label = Just ( 470, 262 ) }
        , Scene.cable { id = "sun-srne", d = "M1300 210 V300", watts = m.sunToSrne, kind = Solar, reverse = False, label = Just ( 1350, 262 ) }
        , Scene.cable { id = "felicity-battery", d = "M385 560 V640", watts = abs m.felicityToBattery, kind = Battery, reverse = m.felicityToBattery < 0, label = Just ( 450, 600 ) }
        , Scene.cable { id = "felicity-house", d = "M480 400 H690", watts = m.felicityToHouse, kind = Ac, reverse = False, label = Just ( 585, 400 ) }
        , Scene.cable { id = "felicity-ecoflow", d = "M480 470 H600 V680 H690", watts = m.felicityToEcoflow, kind = Ac, reverse = False, label = Just ( 600, 600 ) }
        , Scene.cable { id = "felicity-24v", d = "M480 520 H540 V1000 H1290 V880", watts = m.felicityToPlug24, kind = Ac, reverse = False, label = Just ( 1160, 1000 ) }
        , Scene.cable { id = "srne-battery", d = "M1300 500 V640", watts = abs m.srneToBattery, kind = Battery, reverse = m.srneToBattery < 0, label = Just ( 1360, 570 ) }
        , Scene.cable { id = "srne-ecoflow", d = "M1220 450 H1110 V640 H940", watts = m.srneToEcoflow, kind = Dc, reverse = False, label = Just ( 1110, 545 ) }
        , Scene.cable { id = "ecoflow-network", d = "M940 735 H1010", watts = m.ecoflowToNetwork, kind = Network, reverse = False, label = Just ( 975, 700 ) }
        , Svg.path [ SA.d "M720 775 V795", SA.stroke "#2b2e33", SA.strokeWidth "8", SA.strokeLinecap "round" ] []
        , if m.felicity.node.id /= Nothing || m.plug24.node.id /= Nothing then
            clickable Controls.FelicityKind (t "energyflow.controls.openFelicity" []) ( 470, 305 ) False (Scene.felicityInverter 295 300 m.sunToFelicity mainSoc)

          else
            Scene.felicityInverter 295 300 m.sunToFelicity mainSoc
        , let
            packs =
                Scene.mainPackCount (banks.main |> Maybe.map .description) (banks.main |> Maybe.map .capacityWh)

            packKwh =
                banks.main |> Maybe.map (\b_ -> toFloat (round (b_.capacityWh / toFloat packs / 100)) / 10) |> Maybe.withDefault 4.8
          in
          Scene.mainRack 295 640 mainSoc m.felicity.batteryState packs packKwh
        , Scene.house 690 290 m.felicityToHouse
        , case m.ecoflow.node.id of
            Just _ ->
                clickable Controls.EcoKind (t "energyflow.controls.openEco" []) ( 935, 615 ) False ecoDrawing

            Nothing ->
                ecoDrawing
        , Scene.ecoflowExtraBattery 690 795
        , case m.srne.node.id of
            Just _ ->
                clickable Controls.SrneKind (t "energyflow.controls.openSrne" []) ( 1372, 305 ) srneIncident srneDrawing

            Nothing ->
                srneDrawing
        , if canOpenBank "b24" then
            Svg.g
                [ attribute "role" "button"
                , attribute "tabindex" "0"
                , attribute "aria-label" (t "energyflow.bank.open" [])
                , SA.class "ef-clickable"
                , testid "ef-open-bank"
                , onClick (OpenBank "b24")
                , keyActivate (OpenBank "b24")
                ]
                [ bankDrawing ]

          else
            bankDrawing
        , Scene.network 1000 680 m.ecoflowToNetwork
        , case m.plug24.node.id of
            Just _ ->
                clickableWith "ef-open-plug24"
                    Controls.FelicityKind
                    (t "energyflow.controls.openPlug24" [])
                    Nothing
                    False
                    (Svg.g []
                        [ Scene.smartPlug 900 1000 m.plug24On
                        , Svg.rect [ SA.x "700", SA.y "1022", SA.width "400", SA.height "34", SA.fill "transparent" ] []
                        ]
                    )

            Nothing ->
                Scene.smartPlug 900 1000 m.plug24On
        , Scene.label
            (lbl "label-sun" 40 196 220 (t "energyflow.label.sun" []) (Fmt.watts sunW)
                |> (\l -> { l | sub = Just (sunSub t m), tone = Just "tone-sun" })
            )
        , Scene.label
            (lbl "label-felicity" 40 350 230 (t "energyflow.label.inverter" []) (Fmt.watts m.felicity.acOut)
                |> (\l -> { l | sub = Just (t "energyflow.label.acOut" []), stale = staleText t now m.felicity.node })
            )
        , Scene.label
            (lbl "label-felicity-battery" 22 690 266 (t "energyflow.label.mainBattery" []) (pct mainSoc)
                |> (\l ->
                        { l
                            | sub = Just (batteryWords t m.felicity.batteryState m.felicityToBattery)
                            , extra = Just (ofCap banks.main)
                            , tone = Just ("tone-" ++ FM.stateName m.felicity.batteryState)
                        }
                   )
            )
        , Scene.label
            (lbl "label-house" 985 300 215 (t "energyflow.label.house" []) (Fmt.watts m.felicityToHouse)
                |> (\l -> { l | sub = Just (t "energyflow.label.houseSub" []) })
            )
        , Scene.label
            (lbl "label-ecoflow" 700 885 250 (t "energyflow.label.ecoflow" []) (pct ecoSoc)
                |> (\l ->
                        { l
                            | sub = Just (ecoWords t m)
                            , extra = Just (ofCap banks.eco)
                            , tone = Just ("tone-" ++ FM.stateName m.ecoflow.batteryState)
                            , stale = staleText t now m.ecoflow.node
                        }
                   )
            )
        , Scene.label
            (lbl "label-network" 1010 800 180 (t "energyflow.label.network" []) (Fmt.watts m.ecoflowToNetwork)
                |> (\l -> { l | sub = Just (networkNames m) })
            )
        , Scene.label
            (lbl "label-srne"
                (if hasAlert then
                    1380

                 else
                    1395
                )
                300
                (if hasAlert then
                    210

                 else
                    190
                )
                (t "energyflow.label.srne" [])
                (Fmt.watts m.sunToSrne)
                |> (\l ->
                        { l
                            | sub = m.srne.generatedTodayKwh |> Maybe.map (\k -> t "energyflow.label.kwhToday" [ ( "kwh", Fmt.toFixed 2 k ) ])
                            , stale = staleText t now m.srne.node
                            , alert = srneAlert
                        }
                   )
            )
        , Scene.label
            (lbl "label-battery24"
                1400
                660
                190
                (t "energyflow.label.battery24" [])
                (if b24Disconnected then
                    "—"

                 else
                    pct b24Soc
                )
                |> (\l ->
                        { l
                            | sub = Just (b24Sub t m b24Disconnected)
                            , extra =
                                if b24Disconnected then
                                    m.srne.batteryVoltage |> Maybe.map (\bv -> Fmt.toFixed 1 bv ++ " V")

                                else
                                    Just (ofCap banks.b24)
                            , tone = Just (b24Tone m b24Disconnected)
                        }
                   )
            )
        , Svg.g [ testid "label-plug24", SA.transform "translate(900 1045)" ]
            [ Svg.text_
                [ SA.textAnchor "middle"
                , SA.class
                    ("ef-plug-text "
                        ++ (if m.plug24On then
                                "is-on"

                            else
                                ""
                           )
                    )
                ]
                [ Svg.text plugLabel ]
            ]
        ]


type alias Readout =
    { key : String
    , title : String
    , value : String
    , sub : Maybe String
    , tone : Maybe String
    , stale : Maybe String
    , alert : Maybe LabelAlert
    , open : Maybe Controls.Kind
    }


{-| The Felicity's live numbers at the top of its popover. -}
felicityInfo : T -> FlowModel -> StorageRuntime -> Int -> List (Html msg)
felicityInfo t m storage now =
    let
        fact tid label value =
            div [] [ Html.dt [] [ text label ], Html.dd [ testid tid ] [ text value ] ]

        battery =
            pct (orMaybe (storage.banks.main |> Maybe.andThen .socPct) m.felicity.soc)
                ++ " · "
                ++ batteryWords t m.felicity.batteryState m.felicityToBattery
    in
    [ Html.dl [ class "efc-facts" ]
        (List.concat
            [ [ fact "efc-felicity-pv" (t "energyflow.label.sun" []) (Fmt.watts m.sunToFelicity)
              , fact "efc-felicity-acout" (t "energyflow.label.acOut" []) (Fmt.watts m.felicity.acOut)
              , fact "efc-felicity-battery" (t "energyflow.label.mainBattery" []) battery
              ]
            , case staleText t now m.felicity.node of
                Just st ->
                    [ p [ class "efc-muted" ] [ text st ] ]

                Nothing ->
                    []
            ]
        )
    ]


phoneReadouts : T -> FlowModel -> StorageRuntime -> Int -> Html Msg
phoneReadouts t m s now =
    let
        banks =
            s.banks

        b24Disconnected =
            Maybe.map .state m.srne.health == Just Srne.BatteryDisconnected

        item key title val =
            Readout key title val Nothing Nothing Nothing Nothing Nothing

        items =
            [ item "sun" (t "energyflow.label.sun" []) (Fmt.watts (m.sunToFelicity + m.sunToSrne))
                |> (\it -> { it | tone = Just "tone-sun", sub = Just (sunSub t m) })
            , item "house" (t "energyflow.label.house" []) (Fmt.watts m.felicityToHouse)
                |> (\it -> { it | sub = Just (t "energyflow.label.houseSub" []) })
            , item "felicity-battery" (t "energyflow.label.mainBattery" []) (pct (orMaybe (banks.main |> Maybe.andThen .socPct) m.felicity.soc))
                |> (\it -> { it | sub = Just (batteryWords t m.felicity.batteryState m.felicityToBattery), tone = Just ("tone-" ++ FM.stateName m.felicity.batteryState) })
            , item "battery24"
                (t "energyflow.label.battery24" [])
                (if b24Disconnected then
                    "—"

                 else
                    pct (orMaybe (banks.b24 |> Maybe.andThen .socPct) m.srne.soc)
                )
                |> (\it -> { it | sub = Just (b24Sub t m b24Disconnected), tone = Just (b24Tone m b24Disconnected) })
            , item "felicity" (t "energyflow.label.inverter" []) (Fmt.watts m.felicity.acOut)
                |> (\it ->
                        { it
                            | sub =
                                Just
                                    (case m.plug24.node.id of
                                        Just _ ->
                                            t "energyflow.label.acOut" []
                                                ++ " · 24V "
                                                ++ (if m.plug24On then
                                                        "ON"

                                                    else
                                                        "OFF"
                                                   )

                                        Nothing ->
                                            t "energyflow.label.acOut" []
                                    )
                            , stale = staleText t now m.felicity.node
                            , open =
                                if m.felicity.node.id /= Nothing || m.plug24.node.id /= Nothing then
                                    Just Controls.FelicityKind

                                else
                                    Nothing
                        }
                   )
            , item "srne" (t "energyflow.label.srne" []) (Fmt.watts m.sunToSrne)
                |> (\it ->
                        { it
                            | stale = staleText t now m.srne.node
                            , alert = srneLabelAlert t m
                            , sub = m.srne.generatedTodayKwh |> Maybe.map (\k -> t "energyflow.label.kwhToday" [ ( "kwh", Fmt.toFixed 2 k ) ])
                            , open = m.srne.node.id |> Maybe.map (\_ -> Controls.SrneKind)
                        }
                   )
            , item "ecoflow" (t "energyflow.label.ecoflow" []) (pct (orMaybe (banks.eco |> Maybe.andThen .socPct) m.ecoflow.soc))
                |> (\it ->
                        { it
                            | sub = Just (ecoWords t m)
                            , tone = Just ("tone-" ++ FM.stateName m.ecoflow.batteryState)
                            , stale = staleText t now m.ecoflow.node
                            , open = m.ecoflow.node.id |> Maybe.map (\_ -> Controls.EcoKind)
                        }
                   )
            , item "network" (t "energyflow.label.network" []) (Fmt.watts m.ecoflowToNetwork)
                |> (\it -> { it | sub = Just (networkNames m) })
            ]
    in
    div [ class "ef-ro", testid "ef-readouts" ] (List.map readout items)


readout : Readout -> Html Msg
readout it =
    let
        body =
            List.filterMap identity
                [ Just
                    (span [ class "ef-ro-title" ]
                        (text it.title
                            :: (case it.open of
                                    Just _ ->
                                        [ i [ attribute "aria-hidden" "true" ]
                                            [ text
                                                (if Maybe.map .level it.alert == Just "error" then
                                                    "!"

                                                 else
                                                    "⚙"
                                                )
                                            ]
                                        ]

                                    Nothing ->
                                        []
                               )
                        )
                    )
                , Just (Html.b [ class "ef-ro-value" ] [ text it.value ])
                , it.sub
                    |> Maybe.andThen
                        (\sb ->
                            if sb == "" then
                                Nothing

                            else
                                Just (span [ class ("ef-ro-sub " ++ Maybe.withDefault "" it.tone) ] [ text sb ])
                        )
                , it.stale |> Maybe.map (\st -> span [ class "ef-ro-stale" ] [ text st ])
                , it.alert |> Maybe.map (\a -> span [ class ("ef-ro-alert is-" ++ a.level) ] [ text a.text ])
                ]

        cls =
            "ef-ro-item "
                ++ (if it.stale /= Nothing then
                        "is-stale"

                    else
                        ""
                   )
                ++ " "
                ++ (case it.alert of
                        Just a ->
                            "is-alert-" ++ a.level

                        Nothing ->
                            ""
                   )
    in
    case it.open of
        Just kind ->
            button [ type_ "button", class cls, attribute "data-control-trigger" "", testid ("ef-ro-" ++ it.key), onClick (OpenControl kind) ] body

        Nothing ->
            div [ class cls, testid ("ef-ro-" ++ it.key) ] body



-- View


view : Shared -> Model -> Html Msg
view shared model =
    let
        t =
            Shared.tv shared

        locale =
            I18n.localeCode shared.i18n.locale

        zone =
            zoneOf shared model

        now =
            nowOf shared model

        latest =
            readingsOf shared model

        devices =
            shared.devices

        ready =
            not (List.isEmpty devices) && not (Dict.isEmpty latest)
    in
    if not ready then
        div [ class "ef-root ef-loading", testid "ef-loading" ] [ text (t "energyflow.loading" []) ]

    else
        viewReady shared model t locale zone now latest devices


viewReady : Shared -> Model -> T -> String -> Time.Zone -> Int -> Readings -> List Device -> Html Msg
viewReady shared model t locale zone now latest devices =
    let
        model0 =
            FM.build latest devices now

        storage =
            Storage.compute
                { latest = latest
                , devices = devices
                , overrides =
                    if model.whatIfOn then
                        Just model.overrides

                    else
                        Nothing
                , now = now
                , zone = zone
                , estimate = model.estimate
                , v24Hist = model.v24Hist
                , analysis = model.analysis
                , netHist = model.netHist
                , srnePvHist = model.srnePvHist
                , forecast = model.forecast
                , energyForecast = model.energyForecast
                , live = model.replayAt == Nothing
                }

        -- Use our battery estimate everywhere so the page agrees with itself.
        m =
            case storage.banks.main |> Maybe.andThen .socPct of
                Just soc ->
                    let
                        fel =
                            model0.felicity
                    in
                    { model0 | felicity = { fel | soc = Just soc } }

                Nothing ->
                    model0

        anyStale =
            List.any (\n -> n.id /= Nothing && n.stale) [ m.felicity.node, m.ecoflow.node, m.srne.node ]

        srneNeedsAttention =
            case m.srne.health of
                Just h ->
                    List.member h.state [ Srne.Stuck, Srne.BatteryDisconnected, Srne.FaultState ]

                Nothing ->
                    False

        simulating =
            model.whatIfOn && not (Dict.isEmpty model.overrides)

        bankDevice =
            storage.banks.b24
                |> Maybe.andThen .bms
                |> Maybe.andThen (\bms -> find (\d -> d.id == bms.deviceId) devices)

        -- The main bank's master pack, when it is read over RS485 (unipower_bms).
        mainBankDevice =
            storage.banks.main
                |> Maybe.andThen .bms
                |> Maybe.andThen
                    (\bms ->
                        if bms.measured then
                            Just bms

                        else
                            Nothing
                    )
                |> Maybe.andThen (\bms -> find (\d -> d.id == bms.deviceId) devices)

        canOpenBank key =
            case key of
                "b24" ->
                    bankDevice /= Nothing

                "main" ->
                    mainBankDevice /= Nothing

                _ ->
                    False

        ( pillCls, pillText ) =
            if simulating then
                ( "is-sim", t "energyflow.whatif.pill" [] )

            else
                case model.replayAt of
                    Just at ->
                        ( "is-replay", t "energyflow.replay" [ ( "time", LocalTime.clockStr zone at ) ] )

                    Nothing ->
                        if srneNeedsAttention then
                            ( "is-alert", t "energyflow.srneFault.pill" [] )

                        else if anyStale then
                            ( "is-stale", t "energyflow.someStale" [] )

                        else
                            ( "", t "energyflow.live" [] )

        -- Batteries and banks live in the storage panel (the 24 V bank opens its batteries), not in this list.
        panelDevices =
            devices |> List.filter (\d -> d.kind == "felicity_inverter" || (not (Devices.isBatteryDevice d) && d.kind /= "jbd_bms" && d.kind /= "battery_bank" && d.kind /= "unipower_bms"))

        hasPhoto =
            model.photo /= Nothing
    in
    div
        [ class
            ("ef-root efs-root "
                ++ (if hasPhoto then
                        "has-photo"

                    else
                        ""
                   )
            )
        , testid "energy-flow-page"
        , attribute "data-photo"
            (if hasPhoto then
                "true"

             else
                "false"
            )
        ]
        (List.concat
            [ case model.photo of
                Just url ->
                    [ div [ class "ef-page-photo", testid "ef-page-photo", style "background-image" ("url(\"" ++ url ++ "\")"), attribute "aria-hidden" "true" ] [] ]

                Nothing ->
                    []
            , case model.photoLoading of
                Just url ->
                    [ img
                        [ Html.Attributes.src url
                        , style "display" "none"
                        , attribute "aria-hidden" "true"
                        , on "load" (D.succeed (PhotoLoaded url))
                        , on "error" (D.succeed (PhotoFailed url))
                        ]
                        []
                    ]

                Nothing ->
                    []
            , [ header [ class "ef-header" ]
                    [ div []
                        [ h1 [] [ text (t "energyflow.title" []) ]
                        , p [ class "ef-sentence", testid "ef-sentence" ] [ text (Sentence.describe t m storage now) ]
                        ]
                    , div [ class "ef-legend" ]
                        [ span [ class "k-solar" ] [ text (t "energyflow.legend.solar" []) ]
                        , span [ class "k-ac" ] [ text (t "energyflow.legend.ac" []) ]
                        , span [ class "k-battery" ] [ text (t "energyflow.legend.battery" []) ]
                        , span [ class "k-dc" ] [ text "DC 24V" ]
                        , span [ class "k-network" ] [ text (t "energyflow.legend.network" []) ]
                        , span [ class ("ef-pill " ++ pillCls), testid "ef-freshness" ] [ i [] [], text pillText ]
                        ]
                    ]
              , div [ class "efs-layout" ]
                    [ div [ class "ef-scene-wrap" ]
                        ([ scene t m storage now canOpenBank
                         , phoneReadouts t m storage now
                         ]
                            ++ (case model.control of
                                    Just c ->
                                        [ Html.map ControlMsg
                                            (if c.kind == Controls.FelicityKind then
                                                Controls.viewWith shared (felicityInfo t m storage now) c

                                             else
                                                Controls.view shared c
                                            )
                                        ]

                                    Nothing ->
                                        []
                               )
                        )
                    , storagePanel model t locale zone storage now canOpenBank (inverterCard t model m.felicity.node.id latest now)
                    ]
              ]
            , if model.replayAt == Nothing then
                [ div [ class "ef-devices" ] [ Html.map DevicesMsg (Devices.viewPanel shared panelDevices shared.readings model.devicesUi) ] ]

              else
                []
            , case ( model.bankOpen, bankDevice, mainBankDevice ) of
                ( Just "main", _, Just md ) ->
                    [ BankDetail.viewUnipower shared
                        { bank = md
                        , latest = latest
                        , bms = storage.banks.main |> Maybe.andThen .bms
                        , now = now
                        , onClose = CloseBank
                        , noOp = NoOp
                        }
                    ]

                ( Just "b24", Just bd, _ ) ->
                    [ BankDetail.view shared
                        { bank = bd
                        , devices = devices
                        , latest = latest
                        , bms = storage.banks.b24 |> Maybe.andThen .bms
                        , controllerId = m.srne.node.id
                        , now = now
                        , onClose = CloseBank
                        , noOp = NoOp
                        , history =
                            case model.bankHistory of
                                Just h ->
                                    Html.map BankHistoryMsg (DH.view shared Devices.prettyMetric (DH.metricsOf (Dict.get (DH.deviceId h) shared.readings |> Maybe.withDefault Dict.empty)) h)

                                Nothing ->
                                    text ""
                        , historyId = model.bankHistory |> Maybe.map DH.deviceId |> Maybe.withDefault bd.id
                        , onHistory = BankHistoryShow
                        , onHistoryBack = BankHistoryShow bd.id
                        }
                    ]

                _ ->
                    []
            , [ Html.map DevicesMsg (Devices.viewDialog shared devices shared.readings model.devicesUi) ]
            ]
        )
