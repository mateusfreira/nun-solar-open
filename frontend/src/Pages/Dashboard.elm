module Pages.Dashboard exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| The "Dashboard" page (energy overview): the Energy Flow card with its
device tiles, the Shine Historical Data chart of each Felicity cloud plant,
Forecast & Weather, the Energy Overview chart (click it to create a rule) and
the Device Power bubbles.
-}

import Api exposing (Device)
import Dict exposing (Dict)
import Html exposing (Html, a, div, text)
import Html.Attributes as HA exposing (class, style)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Dashboard.Charts as Charts
import Pages.Dashboard.Dates as Dates
import Pages.Dashboard.DevicePanel as Panel
import Pages.Dashboard.Devices as Dev
import Pages.Dashboard.Energy as Energy
import Pages.Dashboard.Flow as Flow
import Pages.Dashboard.Types as T exposing (Filter(..), Msg(..), Overview, Shine, SummaryMode(..), ThemeMode(..))
import Ports
import Process
import Set
import Shared exposing (Effect, Event, Shared, testid)
import Task
import Time
import Url


type alias Model =
    T.Model


type alias Msg =
    T.Msg



-- DEVICES OF INTEREST


felicityOf : Shared -> List Device
felicityOf shared =
    List.filter (\d -> d.kind == "felicity_inverter") shared.devices


cloudPlants : Shared -> List Device
cloudPlants shared =
    felicityOf shared |> List.filter (\d -> Api.connString "type" d == Just "fsolar_cloud")


primaryOf : Shared -> Maybe Device
primaryOf shared =
    case felicityOf shared of
        d :: _ ->
            Just d

        [] ->
            List.filter (\d -> d.kind == "ecoflow_delta") shared.devices |> List.head


{-| The voltage→SOC map of the battery linked to the primary inverter, if any.
-}
socMap : Shared -> List ( Float, Float )
socMap shared =
    let
        primaryId =
            primaryOf shared |> Maybe.map .id

        linked =
            shared.devices
                |> List.filter (\d -> Api.metaString [ "role" ] d == Just "battery" && primaryId /= Nothing && Api.metaString [ "linkedInverterId" ] d == primaryId)
                |> List.head
    in
    linked
        |> Maybe.andThen
            (\d ->
                D.decodeValue (D.at [ "voltageSocMap" ] (D.list (D.map2 Tuple.pair (D.field "voltage" D.float) (D.field "soc" D.float)))) d.metadata
                    |> Result.toMaybe
            )
        |> Maybe.withDefault []


{-| Battery SOC of the home: the linked battery's voltage map when there is
one, else what the primary inverter's BMS reports.
-}
batterySoc : Shared -> Float
batterySoc shared =
    let
        primary =
            primaryOf shared

        bms =
            primary |> Maybe.andThen (\p -> Api.metric p.id "battery_soc" shared.readings) |> Maybe.map .value

        table =
            socMap shared

        voltage =
            primary |> Maybe.andThen (\p -> Api.metric p.id "battery_voltage" shared.readings) |> Maybe.map .value
    in
    case ( table, voltage ) of
        ( _ :: _, Just v ) ->
            Energy.interpolateSoc v table

        _ ->
            Maybe.withDefault 0 bms


deviceKey : Shared -> String
deviceKey shared =
    if not shared.devicesLoaded then
        ""

    else
        String.join "|"
            [ felicityOf shared |> List.head |> Maybe.map .id |> Maybe.withDefault "-"
            , primaryOf shared |> Maybe.map .id |> Maybe.withDefault "-"
            , cloudPlants shared |> List.map .id |> String.join ","
            , if List.isEmpty (socMap shared) then
                "soc"

              else
                "volt"
            ]


urlRange : Shared -> Maybe ( String, String )
urlRange shared =
    let
        params =
            shared.url.query
                |> Maybe.withDefault ""
                |> String.split "&"
                |> List.filterMap
                    (\kv ->
                        case String.split "=" kv of
                            [ k, v ] ->
                                Just ( k, Url.percentDecode v |> Maybe.withDefault v )

                            _ ->
                                Nothing
                    )
                |> Dict.fromList
    in
    case ( Dict.get "from" params, Dict.get "to" params ) of
        ( Just from, Just to ) ->
            if Dates.isIsoDate from && Dates.isIsoDate to && from <= to then
                Just ( from, to )

            else
                Nothing

        _ ->
            Nothing



-- INIT


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        model =
            { themeMode = Auto
            , summaryMode = Live
            , popup = Nothing
            , today = Energy.emptyToday
            , hubId = Nothing
            , filter = FAll
            , overrides = Dict.empty
            , tileBusy = Set.empty
            , tileErrors = Dict.empty
            , dialogBusy = Nothing
            , dialogError = Nothing
            , dialogOk = Nothing
            , live = False
            , showSettings = False
            , snapTs = shared.now
            , deviceKey = ""
            , shines = []
            , primaryId = Nothing
            , overview = T.emptyOverview
            , forecast = T.emptyForecast
            , ruleDialog = Nothing
            , price = 0
            , currency = "R$"
            , width = Nothing
            , now = shared.now
            , confirmSeq = 0
            , pendingConfirm = Nothing
            }

        ( synced, syncCmd ) =
            sync shared model
    in
    ( synced
    , Cmd.batch
        [ syncCmd
        , Api.getJson "/api/settings" (D.dict D.value) GotSettings
        , fetchForecast
        , Ports.js (E.object [ ( "kind", E.string "dashboard.watchWidth" ) ])
        , Task.perform (Time.posixToMillis >> MinuteTick) Time.now
        ]
    )


fetchForecast : Cmd Msg
fetchForecast =
    Cmd.batch
        [ Api.getJson "/api/forecast/solar" D.value GotSolar
        , Api.getJson "/api/forecast/weather" D.value GotWeather
        ]


newShine : Shared -> String -> Shine
newShine shared id =
    let
        ( range, from, to ) =
            case urlRange shared of
                Just ( f, t ) ->
                    ( "custom", f, t )

                Nothing ->
                    ( "1d", "", "" )
    in
    { deviceId = id
    , range = range
    , customFrom = from
    , customTo = to
    , data = Nothing
    , loading = True
    , error = Nothing
    , visible = Charts.shineMetrics |> List.filter .defaultVisible |> List.map .field |> Set.fromList
    , socMarks = []
    , showSocMarks = True
    , calendarCollapsed = False
    , hover = Nothing
    , req = 0
    }


{-| (Re)starts what depends on the device list: the Shine charts, the
overview of the primary device and today's totals.
-}
sync : Shared -> Model -> ( Model, Cmd Msg )
sync shared model =
    let
        key =
            deviceKey shared
    in
    if key == model.deviceKey || key == "" then
        ( model, Cmd.none )

    else
        let
            ( shines, shineCmds ) =
                cloudPlants shared
                    |> List.map
                        (\d ->
                            case List.filter (\s -> s.deviceId == d.id) model.shines of
                                existing :: _ ->
                                    ( existing, Cmd.none )

                                [] ->
                                    fetchShine (newShine shared d.id)
                        )
                    |> List.unzip

            hub =
                felicityOf shared |> List.head |> Maybe.map .id

            primary =
                primaryOf shared |> Maybe.map .id

            withIds =
                { model | deviceKey = key, shines = shines, hubId = hub, primaryId = primary }

            ( overview, overviewCmd ) =
                case primary of
                    Just p ->
                        refreshOverview shared p withIds model.overview

                    Nothing ->
                        ( model.overview, Cmd.none )

            todayCmd =
                case hub of
                    Just h ->
                        if hub /= model.hubId then
                            fetchToday h

                        else
                            Cmd.none

                    Nothing ->
                        Cmd.none
        in
        ( { withIds | overview = overview }
        , Cmd.batch (todayCmd :: overviewCmd :: shineCmds)
        )


fetchToday : String -> Cmd Msg
fetchToday id =
    Api.getJson ("/api/devices/" ++ id ++ "/chart-history?days=1") Energy.chartHistoryDecoder GotToday


chartHistoryUrl : String -> String -> String -> String -> String
chartHistoryUrl id range from to =
    if range == "custom" then
        "/api/devices/" ++ id ++ "/chart-history?from=" ++ from ++ "&to=" ++ to

    else
        "/api/devices/" ++ id ++ "/chart-history?days=" ++ String.fromInt (T.rangeDays range)


fetchShine : Shine -> ( Shine, Cmd Msg )
fetchShine s =
    if s.range == "custom" && (s.customFrom == "" || s.customTo == "") then
        ( { s | loading = False }, Cmd.none )

    else
        let
            req =
                s.req + 1
        in
        ( { s | loading = True, error = Nothing, req = req }
        , Api.getJson (chartHistoryUrl s.deviceId s.range s.customFrom s.customTo) Energy.chartHistoryDecoder (GotShine s.deviceId req)
        )


historyUrl : String -> String -> Int -> Int -> Maybe Int -> String
historyUrl id metric from to limit =
    "/api/devices/"
        ++ id
        ++ "/readings?metric="
        ++ metric
        ++ "&from="
        ++ String.fromInt from
        ++ "&to="
        ++ String.fromInt to
        ++ (case limit of
                Just l ->
                    "&limit=" ++ String.fromInt l

                Nothing ->
                    ""
           )


overviewWindow : Int -> Overview -> Maybe ( Int, Int )
overviewWindow now o =
    if o.range == "custom" then
        case ( Dates.dateToUtcMs o.customFrom, Dates.dateToUtcMs o.customTo ) of
            ( Just f, Just t ) ->
                Just ( f, t + 86400000 )

            _ ->
                Nothing

    else
        Just ( now - T.rangeDays o.range * 86400000, now )


socMetric : Shared -> String
socMetric shared =
    if List.isEmpty (socMap shared) then
        "battery_soc"

    else
        "battery_voltage"


seriesCmds : Shared -> String -> Int -> ( Int, Int ) -> List (Cmd Msg)
seriesCmds shared id req ( from, to ) =
    let
        series metric key =
            Api.getJson (historyUrl id metric from to (Just 100000)) Energy.pointsDecoder (GotOverviewSeries req key)
    in
    [ series "pv_power" "pvPower"
    , series "ac_output_power" "outputPower"
    , series (socMetric shared) "batterySoc"
    ]


{-| Loads the three series and the daily breakdown for the current range.
-}
refreshOverview : Shared -> String -> Model -> Overview -> ( Overview, Cmd Msg )
refreshOverview shared id model o =
    case overviewWindow model.now o of
        Nothing ->
            ( { o | loading = False }, Cmd.none )

        Just window ->
            let
                req =
                    o.req + 1
            in
            ( { o | loading = True, req = req, pending = Dict.empty, failed = False }
            , Cmd.batch
                (Api.getJson (chartHistoryUrl id o.range o.customFrom o.customTo) Energy.chartHistoryDecoder (GotOverviewDaily req)
                    :: seriesCmds shared id req window
                )
            )


buildPoints : Shared -> Int -> Dict String (List ( Int, Float )) -> List T.OverviewPoint
buildPoints shared days pending =
    let
        bucketMs =
            if days <= 1 then
                60000

            else if days <= 3 then
                5 * 60000

            else
                10 * 60000

        table =
            socMap shared

        transformSoc v =
            if List.isEmpty table then
                v

            else
                Energy.interpolateSoc v table

        add key transform items acc =
            List.foldl
                (\( ts, v ) d ->
                    let
                        b =
                            (ts // bucketMs) * bucketMs

                        p =
                            Dict.get b d |> Maybe.withDefault { timestamp = b, pv = Nothing, out = Nothing, soc = Nothing }

                        value =
                            Just (transform v)
                    in
                    Dict.insert b
                        (case key of
                            "pvPower" ->
                                { p | pv = value }

                            "outputPower" ->
                                { p | out = value }

                            _ ->
                                { p | soc = value }
                        )
                        d
                )
                acc
                items

        get k =
            Dict.get k pending |> Maybe.withDefault []
    in
    Dict.empty
        |> add "pvPower" identity (get "pvPower")
        |> add "outputPower" identity (get "outputPower")
        |> add "batterySoc" transformSoc (get "batterySoc")
        |> Dict.values



-- UPDATE


updateShine : String -> (Shine -> ( Shine, Cmd Msg )) -> Model -> ( Model, Cmd Msg, List Effect )
updateShine id fn model =
    let
        ( shines, cmds ) =
            model.shines
                |> List.map
                    (\s ->
                        if s.deviceId == id then
                            fn s

                        else
                            ( s, Cmd.none )
                    )
                |> List.unzip
    in
    ( { model | shines = shines }, Cmd.batch cmds, [] )


sendCommand : String -> List Dev.Command -> (Result Http.Error () -> Msg) -> Cmd Msg
sendCommand id commands toMsg =
    Api.sendJson "POST"
        ("/api/devices/" ++ id ++ "/command")
        (E.object [ ( "commands", E.list (\( code, value ) -> E.object [ ( "code", E.string code ), ( "value", value ) ]) commands ) ])
        (D.succeed ())
        toMsg


deviceById : Shared -> String -> Maybe Device
deviceById shared id =
    List.filter (\d -> d.id == id) shared.devices |> List.head


readsOf : Shared -> String -> Dict String Api.Reading
readsOf shared id =
    Dict.get id shared.readings |> Maybe.withDefault Dict.empty


{-| Drops optimistic switch values once the device reports the same state.
-}
pruneOverrides : Shared -> Model -> Model
pruneOverrides shared model =
    { model
        | overrides =
            Dict.filter
                (\id o ->
                    case deviceById shared id of
                        Just d ->
                            (Dev.deviceToggle d.kind (readsOf shared id) |> Maybe.andThen .isOn) /= Just o

                        Nothing ->
                            False
                )
                model.overrides
    }


setOverview : Model -> Overview -> Model
setOverview model o =
    { model | overview = o }


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model0 =
    let
        model =
            pruneOverrides shared model0

        o =
            model.overview

        fc =
            model.forecast
    in
    case msg of
        NoOp ->
            ( model, Cmd.none, [] )

        SyncDevices ->
            let
                ( m, c ) =
                    sync shared model
            in
            ( m, c, [] )

        Tick t ->
            ( { model | now = t }, Cmd.none, [] )

        MinuteTick t ->
            ( { model | now = t }, Cmd.none, [] )

        Width w ->
            ( { model | width = Just w }, Cmd.none, [] )

        FromJs v ->
            case D.decodeValue (D.map2 Tuple.pair (D.field "kind" D.string) (D.maybe (D.field "width" D.float))) v of
                Ok ( "dashboard.width", Just w ) ->
                    ( { model | width = Just w }, Cmd.none, [] )

                _ ->
                    ( model, Cmd.none, [] )

        SetThemeMode m ->
            ( { model | themeMode = m }, Cmd.none, [] )

        SetSummaryMode m ->
            ( { model | summaryMode = m }, Cmd.none, [] )

        OpenPopup id ->
            ( { model | popup = Just id, dialogBusy = Nothing, dialogError = Nothing, dialogOk = Nothing, live = False, showSettings = False }
            , Task.perform (Time.posixToMillis >> SnapAt) Time.now
            , []
            )

        ClosePopup ->
            ( { model | popup = Nothing, live = False }, Cmd.none, [] )

        SetFilter f ->
            ( { model | filter = f }, Cmd.none, [] )

        Toggle id to ->
            case toggleOf shared id of
                Just t ->
                    ( { model | tileBusy = Set.insert id model.tileBusy, tileErrors = Dict.remove id model.tileErrors }
                    , sendCommand id (pick to t) (ToggleDone id to)
                    , []
                    )

                Nothing ->
                    ( model, Cmd.none, [] )

        ToggleDone id to result ->
            case result of
                Ok () ->
                    ( { model | tileBusy = Set.remove id model.tileBusy, overrides = Dict.insert id to model.overrides }, Cmd.none, [] )

                Err e ->
                    ( { model | tileBusy = Set.remove id model.tileBusy, tileErrors = Dict.insert id (errorText e) model.tileErrors }, Cmd.none, [] )

        DialogToggle id to ->
            case toggleOf shared id of
                Just t ->
                    ( { model | dialogBusy = Just "toggle", dialogError = Nothing, dialogOk = Nothing }
                    , sendCommand id (pick to t) (DialogDone id "toggle" (Just to))
                    , []
                    )

                Nothing ->
                    ( model, Cmd.none, [] )

        DialogAction id key ->
            case findAction shared id key of
                Just action ->
                    case action.confirm of
                        Just question ->
                            let
                                cid =
                                    "dashboard-" ++ String.fromInt (model.confirmSeq + 1)
                            in
                            ( { model | confirmSeq = model.confirmSeq + 1, pendingConfirm = Just ( cid, id, key ), dialogOk = Nothing }
                            , Ports.confirmDialog ( cid, question )
                            , []
                            )

                        Nothing ->
                            runAction id action model

                Nothing ->
                    ( model, Cmd.none, [] )

        ConfirmAnswer ( cid, yes ) ->
            case model.pendingConfirm of
                Just ( pending, id, key ) ->
                    if pending == cid then
                        let
                            cleared =
                                { model | pendingConfirm = Nothing }
                        in
                        case ( yes, findAction shared id key ) of
                            ( True, Just action ) ->
                                runAction id action cleared

                            _ ->
                                ( cleared, Cmd.none, [] )

                    else
                        ( model, Cmd.none, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        DialogDone id key toggled result ->
            case result of
                Ok () ->
                    ( { model
                        | dialogBusy = Nothing
                        , dialogOk = Just key
                        , overrides =
                            case toggled of
                                Just to ->
                                    Dict.insert id to model.overrides

                                Nothing ->
                                    model.overrides
                      }
                    , Process.sleep 2500 |> Task.perform (\_ -> ClearOk key)
                    , []
                    )

                Err e ->
                    ( { model | dialogBusy = Nothing, dialogError = Just (errorText e) }, Cmd.none, [] )

        ClearOk key ->
            ( { model
                | dialogOk =
                    if model.dialogOk == Just key then
                        Nothing

                    else
                        model.dialogOk
              }
            , Cmd.none
            , []
            )

        ToggleLive ->
            ( { model | live = not model.live }, Task.perform (Time.posixToMillis >> SnapAt) Time.now, [] )

        RefreshSnapshot ->
            ( model, Task.perform (Time.posixToMillis >> SnapAt) Time.now, [] )

        SnapAt t ->
            ( { model | snapTs = t, now = t }, Cmd.none, [] )

        ShowSettings b ->
            ( { model | showSettings = b }, Cmd.none, [] )

        GotSettings (Ok s) ->
            let
                str k =
                    Dict.get k s |> Maybe.andThen (\v -> D.decodeValue D.string v |> Result.toMaybe)
            in
            ( { model
                | price = str "electricity_price" |> Maybe.andThen String.toFloat |> Maybe.withDefault model.price
                , currency = str "currency" |> Maybe.withDefault model.currency
              }
            , Cmd.none
            , []
            )

        GotSettings (Err _) ->
            ( model, Cmd.none, [] )

        GotToday (Ok h) ->
            case Energy.todayEnergy shared.zone 0.4 h.timeline of
                Just t ->
                    ( { model | today = t }, Cmd.none, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        GotToday (Err _) ->
            ( model, Cmd.none, [] )

        RefreshToday ->
            ( model, model.hubId |> Maybe.map fetchToday |> Maybe.withDefault Cmd.none, [] )

        ShineRange id r ->
            updateShine id
                (\s ->
                    if s.range == r then
                        ( s, Cmd.none )

                    else
                        fetchShine { s | range = r }
                )
                model

        ShineRetry id ->
            updateShine id fetchShine model

        ShineCustom id isFrom v ->
            updateShine id
                (\s ->
                    fetchShine
                        (if isFrom then
                            { s | customFrom = v }

                         else
                            { s | customTo = v }
                        )
                )
                model

        GotShine id req result ->
            updateShine id
                (\s ->
                    if s.req /= req then
                        ( s, Cmd.none )

                    else
                        case result of
                            Ok h ->
                                case ( List.head h.timeline, List.head (List.reverse h.timeline) ) of
                                    ( Just first, Just last ) ->
                                        ( { s | data = Just h, loading = False }
                                        , Api.getJson (historyUrl id "battery_soc" first.timestamp last.timestamp Nothing) Energy.pointsDecoder (GotShineSoc id req)
                                        )

                                    _ ->
                                        ( { s | data = Just h, loading = False, socMarks = [] }, Cmd.none )

                            Err e ->
                                ( { s | loading = False, error = Just (errorText e) }, Cmd.none )
                )
                model

        GotShineSoc id req result ->
            updateShine id
                (\s ->
                    if s.req /= req then
                        ( s, Cmd.none )

                    else
                        ( { s | socMarks = result |> Result.map Energy.detectSocMarks |> Result.withDefault [] }, Cmd.none )
                )
                model

        ShineToggleSeries id field ->
            updateShine id
                (\s ->
                    ( { s
                        | visible =
                            if Set.member field s.visible then
                                Set.remove field s.visible

                            else
                                Set.insert field s.visible
                      }
                    , Cmd.none
                    )
                )
                model

        ShineToggleMarks id ->
            updateShine id (\s -> ( { s | showSocMarks = not s.showSocMarks }, Cmd.none )) model

        ShineCollapse id ->
            updateShine id (\s -> ( { s | calendarCollapsed = not s.calendarCollapsed }, Cmd.none )) model

        ShineHover id h ->
            updateShine id (\s -> ( { s | hover = h }, Cmd.none )) model

        OverviewRange r ->
            if r == o.range then
                ( model, Cmd.none, [] )

            else
                withOverview shared model { o | range = r, picker = Nothing }

        OverviewRetry ->
            withOverview shared model o

        OverviewCustom isFrom v ->
            withOverview shared
                model
                (if isFrom then
                    { o | customFrom = v }

                 else
                    { o | customTo = v }
                )

        OverviewRefresh ->
            case ( model.primaryId, overviewWindow model.now o ) of
                ( Just id, Just window ) ->
                    ( setOverview model { o | req = o.req + 1, pending = Dict.empty }, Cmd.batch (seriesCmds shared id (o.req + 1) window), [] )

                _ ->
                    ( model, Cmd.none, [] )

        OverviewDailyRefresh ->
            case ( model.primaryId, overviewWindow model.now o ) of
                ( Just id, Just _ ) ->
                    ( model, Api.getJson (chartHistoryUrl id o.range o.customFrom o.customTo) Energy.chartHistoryDecoder (GotOverviewDaily o.req), [] )

                _ ->
                    ( model, Cmd.none, [] )

        GotOverviewSeries req key result ->
            if req /= o.req then
                ( model, Cmd.none, [] )

            else
                case result of
                    Ok pts ->
                        let
                            pending =
                                Dict.insert key pts o.pending
                        in
                        if Dict.size pending == 3 then
                            let
                                points =
                                    buildPoints shared (Charts.effectiveDays o.range o.customFrom o.customTo) pending
                            in
                            ( setOverview model
                                { o
                                    | pending = Dict.empty
                                    , points = points
                                    , loading = False
                                    , failed = False
                                    , lastUpdated =
                                        case List.reverse points of
                                            p :: _ ->
                                                Just p.timestamp

                                            [] ->
                                                o.lastUpdated
                                }
                            , Cmd.none
                            , []
                            )

                        else
                            ( setOverview model { o | pending = pending }, Cmd.none, [] )

                    Err _ ->
                        -- like the original: keep what was shown, stop loading
                        ( setOverview model { o | loading = False, req = o.req + 1, pending = Dict.empty, failed = True }, Cmd.none, [] )

        GotOverviewDaily req result ->
            let
                fallback =
                    case ( model.primaryId, overviewWindow model.now o ) of
                        ( Just id, Just ( from, to ) ) ->
                            Api.getJson (historyUrl id "pv_power" from to (Just 100000)) Energy.pointsDecoder (GotOverviewDailyReadings req)

                        _ ->
                            Cmd.none
            in
            if req /= o.req && req + 1 /= o.req then
                ( model, Cmd.none, [] )

            else
                case result of
                    Ok h ->
                        if not (List.isEmpty h.timeline) then
                            ( setOverview model { o | daily = Energy.computeDailyEnergy shared.zone h.timeline }, Cmd.none, [] )

                        else if not (List.isEmpty h.days) then
                            ( setOverview model { o | daily = List.map (\( d, kwh ) -> { date = d, pvKwh = kwh, selfConsumedKwh = 0, gridInputKwh = 0, feedOutputKwh = 0, consumptionKwh = 0 }) h.days }, Cmd.none, [] )

                        else
                            ( model, fallback, [] )

                    Err _ ->
                        ( model, fallback, [] )

        GotOverviewDailyReadings _ result ->
            ( setOverview model { o | daily = result |> Result.map (Energy.computeDailyKwhFromReadings shared.zone) |> Result.withDefault [] }, Cmd.none, [] )

        OverviewCollapse ->
            ( setOverview model { o | calendarCollapsed = not o.calendarCollapsed }, Cmd.none, [] )

        OverviewHover h ->
            ( setOverview model { o | hover = h }, Cmd.none, [] )

        OverviewClick click ->
            let
                days =
                    Charts.effectiveDays o.range o.customFrom o.customTo
            in
            case List.drop click.index o.points |> List.head of
                Just p ->
                    let
                        values =
                            List.filterMap identity
                                [ p.pv |> Maybe.map (Tuple.pair "pvPower")
                                , p.out |> Maybe.map (Tuple.pair "outputPower")
                                , p.soc |> Maybe.map (Tuple.pair "batterySoc")
                                ]
                    in
                    if List.isEmpty values then
                        ( model, Cmd.none, [] )

                    else
                        ( setOverview model { o | picker = Just { time = Charts.overviewLabel shared.zone days p.timestamp, values = values, x = click.chartX, y = click.chartY } }, Cmd.none, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        ClosePicker ->
            ( setOverview model { o | picker = Nothing }, Cmd.none, [] )

        PickSeries key v ->
            case model.primaryId of
                Just id ->
                    let
                        meta =
                            Charts.seriesMeta key

                        lbl =
                            meta.label ++ ": " ++ Energy.toFixed 0 v ++ " " ++ meta.unit

                        rounded =
                            String.fromFloat (toFloat (round (v * 10)) / 10)
                    in
                    ( { model
                        | overview = { o | picker = Nothing }
                        , ruleDialog =
                            Just
                                { deviceId = id
                                , label = lbl
                                , name = lbl ++ " > " ++ rounded
                                , conditionDevice = id
                                , metric = meta.metric
                                , operator = ">"
                                , value = rounded
                                , actionType = "log_event"
                                , message = ""
                                , devices = Nothing
                                , saving = False
                                , error = Nothing
                                }
                      }
                    , Api.getDevices GotRuleDevices
                    , []
                    )

                Nothing ->
                    ( model, Cmd.none, [] )

        ForecastRefresh ->
            ( model, fetchForecast, [] )

        GotSolar result ->
            let
                parsed =
                    result |> Result.toMaybe |> Maybe.andThen (\v -> D.decodeValue (D.field "forecast" D.value) v |> Result.toMaybe)

                watts =
                    parsed |> Maybe.andThen (\v -> D.decodeValue (D.field "watts" (D.keyValuePairs D.float)) v |> Result.toMaybe)

                totals =
                    parsed |> Maybe.andThen (\v -> D.decodeValue (D.field "watt_hours_day" (D.keyValuePairs D.float)) v |> Result.toMaybe)
            in
            ( { model
                | forecast =
                    settleForecast
                        { fc
                            | solar =
                                case watts of
                                    Just ws ->
                                        List.filterMap (\( t, w ) -> Dates.parseDateTime shared.zone t |> Maybe.map (\ts -> ( ts, w ))) ws

                                    Nothing ->
                                        fc.solar
                            , dailyTotals =
                                case totals of
                                    Just ts ->
                                        List.map (\( d, wh ) -> ( d, wh / 1000 )) ts

                                    Nothing ->
                                        fc.dailyTotals
                            , solarDone = Just True
                        }
              }
            , Cmd.none
            , []
            )

        GotWeather result ->
            let
                weather =
                    result |> Result.toMaybe |> Maybe.andThen (\v -> D.decodeValue (D.field "weather" D.value) v |> Result.toMaybe)
            in
            ( { model | forecast = settleForecast (applyWeather shared model.now weather { fc | weatherDone = Just True }) }, Cmd.none, [] )

        ForecastHover isSolar h ->
            ( { model
                | forecast =
                    if isSolar then
                        { fc | hoverSolar = h }

                    else
                        { fc | hoverWeather = h }
              }
            , Cmd.none
            , []
            )

        CloseRuleDialog ->
            ( { model | ruleDialog = Nothing }, Cmd.none, [] )

        GotRuleDevices result ->
            updateRule model (\d -> { d | devices = Just (Result.withDefault shared.devices result) })

        RuleName v ->
            updateRule model (\d -> { d | name = v })

        RuleDevice v ->
            updateRule model
                (\d ->
                    let
                        allowed =
                            readsOf shared v |> Dict.keys
                    in
                    { d
                        | conditionDevice = v
                        , metric =
                            if List.member d.metric allowed then
                                d.metric

                            else if d.metric == "" then
                                List.head allowed |> Maybe.withDefault ""

                            else
                                ""
                    }
                )

        RuleMetric v ->
            updateRule model (\d -> { d | metric = v })

        RuleOperator v ->
            updateRule model (\d -> { d | operator = v })

        RuleValue v ->
            updateRule model (\d -> { d | value = v })

        RuleActionType v ->
            updateRule model (\d -> { d | actionType = v })

        RuleMessage v ->
            updateRule model (\d -> { d | message = v })

        SaveRule ->
            case model.ruleDialog of
                Just d ->
                    if String.trim d.name == "" then
                        updateRule model (\r -> { r | error = Just "Rule name is required" })

                    else if d.conditionDevice == "" || d.metric == "" then
                        updateRule model (\r -> { r | error = Just "Each condition needs a device and a metric" })

                    else if d.actionType == "telegram_message" && String.trim d.message == "" then
                        updateRule model (\r -> { r | error = Just "Telegram message is required" })

                    else
                        let
                            body =
                                E.object
                                    [ ( "name", E.string (String.trim d.name) )
                                    , ( "description", E.string "" )
                                    , ( "enabled", E.bool True )
                                    , ( "cooldownMs", E.int 60000 )
                                    , ( "condition"
                                      , E.object
                                            [ ( "deviceId", E.string d.conditionDevice )
                                            , ( "metricName", E.string d.metric )
                                            , ( "operator", E.string d.operator )
                                            , ( "value", E.float (String.toFloat d.value |> Maybe.withDefault 0) )
                                            ]
                                      )
                                    , ( "actions"
                                      , E.list identity
                                            [ E.object
                                                [ ( "type", E.string d.actionType )
                                                , ( "payload", E.object [ ( "message", E.string d.message ) ] )
                                                ]
                                            ]
                                      )
                                    , ( "onFailurePolicy", E.string "stop" )
                                    , ( "retryAfterMs", E.int 300000 )
                                    ]

                            ( m, _, _ ) =
                                updateRule model (\r -> { r | saving = True, error = Nothing })
                        in
                        ( m, Api.sendJson "POST" "/api/rules" body D.value RuleSaved, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        RuleSaved (Ok _) ->
            ( { model | ruleDialog = Nothing }, Cmd.none, [ Shared.Toast Shared.ToastSuccess "Rule created" ] )

        RuleSaved (Err e) ->
            updateRule model (\r -> { r | saving = False, error = Just (errorText e) })


toggleOf : Shared -> String -> Maybe Dev.Toggle
toggleOf shared id =
    deviceById shared id |> Maybe.andThen (\d -> Dev.deviceToggle d.kind (readsOf shared id))


pick : Bool -> Dev.Toggle -> List Dev.Command
pick to t =
    if to then
        t.on

    else
        t.off


updateRule : Model -> (T.RuleDialog -> T.RuleDialog) -> ( Model, Cmd Msg, List Effect )
updateRule model fn =
    ( { model | ruleDialog = Maybe.map fn model.ruleDialog }, Cmd.none, [] )


withOverview : Shared -> Model -> Overview -> ( Model, Cmd Msg, List Effect )
withOverview shared model o =
    case model.primaryId of
        Just id ->
            let
                ( o2, cmd ) =
                    refreshOverview shared id model o
            in
            ( { model | overview = o2 }, cmd, [] )

        Nothing ->
            ( { model | overview = o }, Cmd.none, [] )


findAction : Shared -> String -> String -> Maybe Dev.Action
findAction shared id key =
    deviceById shared id
        |> Maybe.andThen (\d -> Dev.deviceActions d.kind (readsOf shared id) |> List.filter (\a -> a.key == key) |> List.head)


runAction : String -> Dev.Action -> Model -> ( Model, Cmd Msg, List Effect )
runAction id action model =
    ( { model | dialogBusy = Just action.key, dialogError = Nothing, dialogOk = Nothing }
    , sendCommand id action.commands (DialogDone id action.key Nothing)
    , []
    )


errorText : Http.Error -> String
errorText e =
    case e of
        Http.BadBody m ->
            if String.isEmpty m then
                "Command failed"

            else
                m

        _ ->
            Api.errorMessage e


settleForecast : T.Forecast -> T.Forecast
settleForecast fc =
    if fc.solarDone /= Nothing && fc.weatherDone /= Nothing then
        { fc | loading = False }

    else
        fc


applyWeather : Shared -> Int -> Maybe D.Value -> T.Forecast -> T.Forecast
applyWeather shared now weather fc =
    case weather of
        Nothing ->
            fc

        Just w ->
            let
                field path dec =
                    D.decodeValue (D.at path dec) w |> Result.toMaybe

                nums path =
                    field path (D.list (D.oneOf [ D.float, D.null 0 ])) |> Maybe.withDefault []

                at i list =
                    List.drop i list |> List.head

                times =
                    field [ "hourly", "time" ] (D.list D.string)

                cloud =
                    nums [ "hourly", "cloud_cover" ]

                precip =
                    nums [ "hourly", "precipitation" ]

                codes =
                    field [ "hourly", "weathercode" ] (D.list (D.oneOf [ D.int, D.map round D.float, D.null 0 ]))

                wind =
                    nums [ "hourly", "wind_speed_10m" ]

                hours =
                    case times of
                        Just ts ->
                            ts
                                |> List.take 48
                                |> List.indexedMap
                                    (\i t ->
                                        Dates.parseDateTime shared.zone t
                                            |> Maybe.map
                                                (\stamp ->
                                                    { timestamp = stamp
                                                    , cloudCover = at i cloud |> Maybe.withDefault 0
                                                    , precipitation = at i precip |> Maybe.withDefault 0
                                                    }
                                                )
                                    )
                                |> List.filterMap identity

                        Nothing ->
                            fc.weather

                severity i code =
                    let
                        p =
                            at i precip |> Maybe.withDefault 0

                        wd =
                            at i wind |> Maybe.withDefault 0
                    in
                    if List.member code [ 95, 96, 99 ] then
                        4

                    else if List.member code [ 65, 67, 75, 77, 82 ] then
                        3

                    else if p > 5 || wd > 60 then
                        2

                    else if p > 1 then
                        1

                    else
                        0

                storm =
                    case codes of
                        Just cs ->
                            let
                                allTimes =
                                    Maybe.withDefault [] times

                                ( maxSev, hoursTo ) =
                                    List.foldl
                                        (\( i, code ) ( ms, ht ) ->
                                            let
                                                sev =
                                                    severity i code

                                                ht2 =
                                                    if sev >= 3 && ht == 999 then
                                                        case at i allTimes |> Maybe.andThen (Dates.parseDateTime shared.zone) of
                                                            Just eventTime ->
                                                                max 0 (toFloat (eventTime - now) / 3600000)

                                                            Nothing ->
                                                                ht

                                                    else
                                                        ht
                                            in
                                            ( max ms sev, ht2 )
                                        )
                                        ( 0, 999 )
                                        (List.indexedMap Tuple.pair (List.take 72 cs))
                            in
                            Just (stormInfo maxSev hoursTo)

                        Nothing ->
                            fc.storm
            in
            { fc
                | current =
                    case field [ "current" ] D.value of
                        Just c ->
                            if c == E.null then
                                fc.current

                            else
                                Just c

                        Nothing ->
                            fc.current
                , weather = hours
                , storm = storm
            }


stormInfo : Int -> Float -> T.Storm
stormInfo severity hoursToStorm =
    let
        ( label, color ) =
            if severity >= 4 then
                ( "Severe Storm", "#ef4444" )

            else if severity >= 3 then
                ( "Storm Warning", "#f59e0b" )

            else if severity >= 2 then
                ( "Heavy Weather", "#eab308" )

            else if severity >= 1 then
                ( "Light Rain", "#3b82f6" )

            else
                ( "Clear", "#22c55e" )
    in
    { severity = severity, hoursToStorm = hoursToStorm, label = label, color = color }



-- SUBSCRIPTIONS


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions shared model =
    let
        cameraOpen =
            case model.popup |> Maybe.andThen (deviceById shared) of
                Just d ->
                    Dev.hasSnapshot d.kind

                Nothing ->
                    False
    in
    Sub.batch
        [ Ports.fromJs FromJs
        , Ports.confirmAnswer ConfirmAnswer
        , if deviceKey shared /= model.deviceKey && shared.devicesLoaded then
            Time.every 50 (\_ -> SyncDevices)

          else
            Sub.none
        , Time.every 30000 (Time.posixToMillis >> MinuteTick)
        , Time.every 60000 (\_ -> OverviewRefresh)
        , Time.every 600000 (\_ -> OverviewDailyRefresh)
        , Time.every 300000 (\_ -> RefreshToday)
        , Time.every 900000 (\_ -> ForecastRefresh)
        , if cameraOpen then
            Time.every
                (if model.live then
                    2000

                 else
                    10000
                )
                (Time.posixToMillis >> SnapAt)

          else
            Sub.none
        ]



-- VIEW


isNight : Shared -> Model -> Bool
isNight shared model =
    case model.themeMode of
        Day ->
            False

        Night ->
            True

        Auto ->
            let
                hour =
                    Time.toHour shared.zone (Time.millisToPosix (max model.now shared.now))
            in
            hour < 6 || hour >= 18


{-| Inner width of a chart card (measured by the island; estimated until then).
-}
chartWidth : Shared -> Model -> Float
chartWidth shared model =
    case model.width of
        Just w ->
            w

        Nothing ->
            let
                vw =
                    toFloat shared.width
            in
            if vw > 768 then
                min 1400 (vw - 240) - 48 - 42

            else if vw > 480 then
                vw - 64 - 28 - 30

            else
                vw - 64 - 16 - 22


isUserDevice : Device -> Bool
isUserDevice d =
    d.kind /= "virtual" && d.kind /= "server"


view : Shared -> Model -> Html Msg
view shared model =
    if not shared.devicesLoaded then
        div [ class "loading" ] [ text "Loading…" ]

    else if List.isEmpty (List.filter isUserDevice shared.devices) then
        div [ class "chart-container", testid "dashboard-empty", style "text-align" "center", style "padding" "32px" ]
            [ div [ style "font-size" "18px", style "font-weight" "700", style "margin-bottom" "8px" ] [ text "No devices yet" ]
            , div [ style "color" "var(--text-secondary)", style "margin-bottom" "16px" ] [ text "Connect your inverter, batteries and plugs to see your home's energy here." ]
            , a [ HA.href "/getting-started", class "dm-btn dm-btn-primary" ] [ text "Get started" ]
            ]

    else
        let
            now =
                max model.now shared.now

            hub =
                felicityOf shared |> List.head

            consumers =
                Flow.consumersOf hub shared.devices

            flow =
                Flow.view
                    { devices = shared.devices
                    , readings = shared.readings
                    , batterySoc = Just (batterySoc shared)
                    , now = now
                    , zone = shared.zone
                    , isNight = isNight shared model
                    , themeMode = model.themeMode
                    , summaryMode = model.summaryMode
                    , today = model.today
                    }

            popup =
                case model.popup |> Maybe.andThen (deviceById shared) of
                    Just d ->
                        [ Panel.dialog model shared.zone now shared.readings d ]

                    Nothing ->
                        [ text "" ]

            ctx =
                { width = chartWidth shared model
                , narrow = shared.width <= 640
                , zone = shared.zone
                , now = now
                , price = model.price
                , currency = model.currency
                }
        in
        div []
            ([ div [ class "efh-container", testid "efh-container" ]
                (flow.scene
                    ++ popup
                    ++ [ flow.summary
                       , Panel.panel model now shared.readings (List.filterMap identity [ hub ] ++ consumers)
                       ]
                )
             ]
                ++ List.map (Charts.shineChart ctx) model.shines
                ++ [ Charts.forecastChart ctx model.forecast ]
                ++ (case model.primaryId of
                        Just _ ->
                            [ Charts.overviewChart ctx model.overview ]

                        Nothing ->
                            []
                   )
                ++ [ Charts.bubbleChart ctx shared.readings shared.devices ]
                ++ (case model.ruleDialog of
                        Just d ->
                            [ Charts.ruleDialog shared.readings d ]

                        Nothing ->
                            [ text "" ]
                   )
            )
