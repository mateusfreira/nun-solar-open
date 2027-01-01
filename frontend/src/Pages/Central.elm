module Pages.Central exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Central Dashboard — the map-first "one view" of the whole property: KPI
strip, immersive scene, property map with live pins, rail cards and
rearrangeable gadgets whose order persists locally (port of
components/central/CentralDashboard.tsx and friends).
-}

import Api exposing (Device)
import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, aside, b, button, div, form, h1, header, input, label, section, small, span, text)
import Html.Attributes exposing (attribute, class, disabled, placeholder, step, style, title, type_, value)
import Html.Events exposing (onClick, onInput, onSubmit, preventDefaultOn)
import Html.Keyed as Keyed
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Central.AcPresets as AcPresets exposing (Preset)
import Pages.Central.Derive as Derive exposing (Snapshot, acModes)
import Pages.Central.Layout as Layout
import Pages.Central.PropertyMap as PropertyMap
import Pages.Central.Scene as Scene
import Pages.Central.WaterChart as WaterChart
import Pages.Central.Weather as Weather exposing (Weather)
import Ports
import Shared exposing (Effect(..), Event, Shared, testid)
import Time
import TimeFmt
import Ui.CentralFmt exposing (jsNum, maybeOr, rnd, toFixed)



-- MODEL


type WeatherState
    = WLoading
    | WUnavailable
    | WLoaded Weather


type alias ClimateOvr =
    { on : Maybe Bool, setTemp : Maybe Float, mode : Maybe Int }


noOvr : ClimateOvr
noOvr =
    { on = Nothing, setTemp = Nothing, mode = Nothing }


type alias PresetRow =
    { name : String, temp : String }


type alias Model =
    { order : List String
    , dragging : Maybe String
    , dragOver : Maybe String
    , selected : Maybe String
    , weather : WeatherState
    , ctrlOverride : Dict String Bool
    , ctrlBusy : Dict String Bool
    , ctrlError : Dict String String
    , climateOvr : Dict String ClimateOvr
    , climateBusy : Dict String Bool
    , climateError : Dict String String
    , acPresetsRaw : Maybe String
    , acDrafts : Dict String String
    , acEditor : Maybe (List PresetRow)
    , acEditorBusy : Bool
    , acEditorError : String
    , acAll : Maybe { temp : Int, total : Int, ok : List String, done : Int }
    , acAllNote : String
    , carOvr : Dict String Bool
    , carBusy : Dict String Bool
    , carError : Dict String String
    , drawerLocked : Maybe (Maybe Bool)
    , drawerBusy : Bool
    , drawerError : String
    , wqFor : Maybe String
    , wqHistory : Dict String (List ( Int, Float ))
    , wqSelected : List String
    }


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        stored =
            Shared.storageGet Layout.storageKey shared
    in
    ( { order = Layout.decodeOrder stored
      , dragging = Nothing
      , dragOver = Nothing
      , selected = Nothing
      , weather = WLoading
      , ctrlOverride = Dict.empty
      , ctrlBusy = Dict.empty
      , ctrlError = Dict.empty
      , climateOvr = Dict.empty
      , climateBusy = Dict.empty
      , climateError = Dict.empty
      , acPresetsRaw = Nothing
      , acDrafts = Dict.empty
      , acEditor = Nothing
      , acEditorBusy = False
      , acEditorError = ""
      , acAll = Nothing
      , acAllNote = ""
      , carOvr = Dict.empty
      , carBusy = Dict.empty
      , carError = Dict.empty
      , drawerLocked = Nothing
      , drawerBusy = False
      , drawerError = ""
      , wqFor = Nothing
      , wqHistory = Dict.empty
      , wqSelected = [ "ph", "temp" ]
      }
    , Cmd.batch
        [ loadWeather
        , Api.getJson "/api/settings" (D.maybe (D.field AcPresets.settingsKey D.string)) AcPresetsLoaded
        , case stored of
            Just _ ->
                Cmd.none

            Nothing ->
                Ports.js (E.object [ ( "kind", E.string "central.storage.get" ), ( "keys", E.list E.string [ Layout.storageKey ] ) ])
        ]
    )


loadWeather : Cmd Msg
loadWeather =
    Api.getJson "/api/forecast/weather" Weather.decoder WeatherLoaded



-- DERIVED


{-| Battery SoC — same wiring as the main dashboard: a battery device linked to
the primary inverter wins over the inverter's own reading.
-}
batterySocOf : Shared -> Maybe Float
batterySocOf shared =
    let
        primaryId =
            case List.filter (\d -> d.kind == "felicity_inverter") shared.devices of
                d :: _ ->
                    Just d.id

                [] ->
                    List.filter (\d -> d.kind == "ecoflow_delta") shared.devices |> List.head |> Maybe.map .id

        linked =
            shared.devices
                |> List.filter (\d -> Api.metaString [ "role" ] d == Just "battery" && primaryId /= Nothing && Api.metaString [ "linkedInverterId" ] d == primaryId)
                |> List.head
    in
    linked |> Maybe.andThen (\b -> Api.metric b.id "battery_soc" shared.readings) |> Maybe.map .value


snapshotOf : Shared -> Snapshot
snapshotOf shared =
    Derive.deriveDomains shared.devices shared.readings (batterySocOf shared)



-- UPDATE


type Msg
    = FromJs D.Value
    | WeatherLoaded (Result Http.Error (Maybe Weather))
    | WeatherTick
    | Select (Maybe String)
    | Move String Int
    | DragStart String
    | DragOver String
    | Drop String
    | DragEnd
    | ControlToggle String Bool
    | ControlDone String Bool (Result Http.Error ())
    | ClimateSend String String E.Value ClimateOvr
    | ClimateDone String ClimateOvr (Result Http.Error ())
    | AcPresetsLoaded (Result Http.Error (Maybe String))
    | AcDraft String String
    | AcSubmit String
    | AcAll Int
    | AcAllDone String (Result Http.Error ())
    | AcEditToggle
    | AcRowName Int String
    | AcRowTemp Int String
    | AcRowRemove Int
    | AcRowAdd
    | AcEditorSave
    | AcEditorSaved String (Result Http.Error ())
    | CarAction String String
    | CarDone String String (Result Http.Error ())
    | DrawerCar String
    | DrawerCarDone String (Result Http.Error ())
    | SceneLock
    | SceneUnlock
    | SceneDone (Result Http.Error ())
    | WqCheck
    | WqLoaded String String (Result Http.Error (List ( Int, Float )))
    | WqToggle String
    | OpenDevice
    | NoOp


command : String -> List ( String, E.Value ) -> (Result Http.Error () -> Msg) -> Cmd Msg
command id cmds toMsg =
    Api.sendJson "POST"
        ("/api/devices/" ++ id ++ "/command")
        (E.object [ ( "commands", E.list (\( c, v ) -> E.object [ ( "code", E.string c ), ( "value", v ) ]) cmds ) ])
        (D.succeed ())
        toMsg


confirm : String -> String -> Cmd Msg
confirm id txt =
    Ports.js (E.object [ ( "kind", E.string "central.confirm" ), ( "id", E.string id ), ( "text", E.string txt ) ])


commit : List String -> Model -> ( Model, Cmd Msg, List Effect )
commit order model =
    ( { model | order = order, dragging = Nothing, dragOver = Nothing }, Cmd.none, [ StorageSet Layout.storageKey (Just (Layout.encodeOrder order)) ] )


errText : Http.Error -> String
errText e =
    case Api.errorMessage e of
        "" ->
            "Command failed"

        m ->
            m


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        NoOp ->
            ( model, Cmd.none, [] )

        FromJs v ->
            case D.decodeValue (D.field "kind" D.string) v of
                Ok "central.storage" ->
                    case D.decodeValue (D.at [ "values", Layout.storageKey ] (D.nullable D.string)) v of
                        Ok stored ->
                            ( { model | order = Layout.decodeOrder stored }, Cmd.none, [] )

                        Err _ ->
                            ( model, Cmd.none, [] )

                Ok "central.confirmed" ->
                    case D.decodeValue (D.map2 Tuple.pair (D.field "id" D.string) (D.field "ok" D.bool)) v of
                        Ok ( id, True ) ->
                            confirmed id model

                        _ ->
                            ( model, Cmd.none, [] )

                _ ->
                    ( model, Cmd.none, [] )

        WeatherLoaded (Ok (Just w)) ->
            ( { model | weather = WLoaded w }, Cmd.none, [] )

        WeatherLoaded _ ->
            ( { model | weather = WUnavailable }, Cmd.none, [] )

        WeatherTick ->
            ( model, loadWeather, [] )

        Select sel ->
            ( { model | selected = sel, drawerLocked = Nothing, drawerError = "", drawerBusy = False }, Cmd.none, [] )

        Move key delta ->
            commit (Layout.moveBy model.order key delta) model

        DragStart key ->
            ( { model | dragging = Just key }, Cmd.none, [] )

        DragOver key ->
            if model.dragOver == Just key then
                ( model, Cmd.none, [] )

            else
                ( { model | dragOver = Just key }, Cmd.none, [] )

        Drop target ->
            case model.dragging of
                Just src ->
                    commit (Layout.reorder model.order src target) model

                Nothing ->
                    ( { model | dragOver = Nothing }, Cmd.none, [] )

        DragEnd ->
            ( { model | dragging = Nothing, dragOver = Nothing }, Cmd.none, [] )

        ControlToggle id next ->
            ( { model | ctrlBusy = Dict.insert id True model.ctrlBusy, ctrlError = Dict.remove id model.ctrlError }
            , command id [ ( "switch_1", E.bool next ) ] (ControlDone id next)
            , []
            )

        ControlDone id next res ->
            case res of
                Ok _ ->
                    ( { model | ctrlBusy = Dict.remove id model.ctrlBusy, ctrlOverride = Dict.insert id next model.ctrlOverride }, Cmd.none, [] )

                Err e ->
                    ( { model | ctrlBusy = Dict.remove id model.ctrlBusy, ctrlError = Dict.insert id (errText e) model.ctrlError }, Cmd.none, [] )

        ClimateSend id code value optimistic ->
            ( { model | climateBusy = Dict.insert id True model.climateBusy, climateError = Dict.remove id model.climateError }
            , command id [ ( code, value ) ] (ClimateDone id optimistic)
            , []
            )

        AcPresetsLoaded res ->
            ( { model | acPresetsRaw = res |> Result.toMaybe |> Maybe.andThen identity }, Cmd.none, [] )

        AcDraft id v ->
            ( { model | acDrafts = Dict.insert id v model.acDrafts }, Cmd.none, [] )

        AcSubmit id ->
            case Dict.get id model.acDrafts |> Maybe.andThen AcPresets.parseTemp of
                Just c ->
                    if Dict.member id model.climateBusy then
                        ( model, Cmd.none, [] )

                    else
                        update shared (ClimateSend id "temp" (E.int c) { noOvr | setTemp = Just (toFloat c) }) { model | acDrafts = Dict.remove id model.acDrafts }

                Nothing ->
                    ( model, Cmd.none, [] )

        AcAll temp ->
            case reachableAcs shared of
                [] ->
                    ( model, Cmd.none, [] )

                acs ->
                    ( { model | acAll = Just { temp = temp, total = List.length acs, ok = [], done = 0 }, acAllNote = "" }
                    , Cmd.batch (List.map (\d -> command d.id [ ( "temp", E.int temp ) ] (AcAllDone d.id)) acs)
                    , []
                    )

        AcAllDone id res ->
            case model.acAll of
                Just run ->
                    let
                        next =
                            { run
                                | done = run.done + 1
                                , ok =
                                    if res == Ok () then
                                        id :: run.ok

                                    else
                                        run.ok
                            }
                    in
                    if next.done < next.total then
                        ( { model | acAll = Just next }, Cmd.none, [] )

                    else
                        let
                            n =
                                List.length next.ok

                            v =
                                String.fromInt next.temp

                            setT i =
                                Dict.update i (\o -> Just { noOvr | on = Maybe.andThen .on o, mode = Maybe.andThen .mode o, setTemp = Just (toFloat next.temp) })
                        in
                        ( { model
                            | acAll = Nothing
                            , climateOvr = List.foldl setT model.climateOvr next.ok
                            , acAllNote =
                                if n == next.total then
                                    Shared.tv shared "ac.allSent" [ ( "n", String.fromInt n ), ( "v", v ) ]

                                else
                                    Shared.tv shared "ac.allPartial" [ ( "ok", String.fromInt n ), ( "n", String.fromInt next.total ), ( "v", v ) ]
                          }
                        , Cmd.none
                        , []
                        )

                Nothing ->
                    ( model, Cmd.none, [] )

        AcEditToggle ->
            case model.acEditor of
                Just _ ->
                    ( { model | acEditor = Nothing, acEditorError = "" }, Cmd.none, [] )

                Nothing ->
                    ( { model | acEditor = Just (acPresets shared model |> List.map (\p -> { name = p.name, temp = String.fromInt p.temp })), acEditorError = "" }, Cmd.none, [] )

        AcRowName i v ->
            ( { model | acEditor = Maybe.map (List.indexedMap (setRow i (\r -> { r | name = v }))) model.acEditor }, Cmd.none, [] )

        AcRowTemp i v ->
            ( { model | acEditor = Maybe.map (List.indexedMap (setRow i (\r -> { r | temp = v }))) model.acEditor }, Cmd.none, [] )

        AcRowRemove i ->
            ( { model | acEditor = Maybe.map (\rs -> List.take i rs ++ List.drop (i + 1) rs) model.acEditor }, Cmd.none, [] )

        AcRowAdd ->
            ( { model | acEditor = Maybe.map (\rs -> rs ++ [ { name = "", temp = "24" } ]) model.acEditor }, Cmd.none, [] )

        AcEditorSave ->
            case model.acEditor of
                Just rows ->
                    if AcPresets.isEditorValid rows && not model.acEditorBusy then
                        let
                            raw =
                                rows
                                    |> List.filterMap (\r -> AcPresets.parseTemp r.temp |> Maybe.map (\t -> { name = r.name, temp = t }))
                                    |> AcPresets.encodePresets
                        in
                        ( { model | acEditorBusy = True, acEditorError = "" }
                        , Api.sendJson "PUT" "/api/settings" (E.object [ ( AcPresets.settingsKey, E.string raw ) ]) (D.succeed ()) (AcEditorSaved raw)
                        , []
                        )

                    else
                        ( model, Cmd.none, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        AcEditorSaved raw res ->
            case res of
                Ok _ ->
                    ( { model | acEditorBusy = False, acEditor = Nothing, acPresetsRaw = Just raw }, Cmd.none, [] )

                Err e ->
                    ( { model | acEditorBusy = False, acEditorError = errText e }, Cmd.none, [] )

        ClimateDone id optimistic res ->
            case res of
                Ok _ ->
                    let
                        cur =
                            Dict.get id model.climateOvr |> Maybe.withDefault noOvr

                        merged =
                            { on = maybeOr cur.on optimistic.on
                            , setTemp = maybeOr cur.setTemp optimistic.setTemp
                            , mode = maybeOr cur.mode optimistic.mode
                            }
                    in
                    ( { model | climateBusy = Dict.remove id model.climateBusy, climateOvr = Dict.insert id merged model.climateOvr }, Cmd.none, [] )

                Err e ->
                    ( { model | climateBusy = Dict.remove id model.climateBusy, climateError = Dict.insert id (errText e) model.climateError }, Cmd.none, [] )

        CarAction id action ->
            if action == "unlock" then
                ( model, confirm ("car:" ++ id) "Unlock the car? This will remotely unlock the doors.", [] )

            else
                sendCar id action model

        CarDone id action res ->
            case res of
                Ok _ ->
                    ( { model | carBusy = Dict.remove id model.carBusy, carOvr = Dict.insert id (action == "lock") model.carOvr }, Cmd.none, [] )

                Err e ->
                    ( { model | carBusy = Dict.remove id model.carBusy, carError = Dict.insert id (errText e) model.carError }, Cmd.none, [] )

        DrawerCar action ->
            case (snapshotOf shared).carId of
                Just id ->
                    if action == "unlock" then
                        ( model, confirm ("drawer:" ++ id) "Unlock the car? This will remotely unlock the doors.", [] )

                    else
                        sendDrawer id action model

                Nothing ->
                    ( model, Cmd.none, [] )

        DrawerCarDone action res ->
            case res of
                Ok _ ->
                    ( { model | drawerBusy = False, drawerLocked = Just (Just (action == "lock")) }, Cmd.none, [] )

                Err e ->
                    ( { model | drawerBusy = False, drawerError = errText e }, Cmd.none, [] )

        SceneLock ->
            case (snapshotOf shared).carId of
                Just id ->
                    ( model, command id [ ( "lock", E.bool True ) ] SceneDone, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        SceneUnlock ->
            case (snapshotOf shared).carId of
                Just id ->
                    ( model, confirm ("scene:" ++ id) "Unlock the car?", [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        SceneDone _ ->
            ( model, Cmd.none, [] )

        WqCheck ->
            let
                qid =
                    (snapshotOf shared).qualityId
            in
            if qid == model.wqFor then
                ( model, Cmd.none, [] )

            else
                ( { model | wqFor = qid, wqHistory = Dict.empty }
                , case qid of
                    Just id ->
                        let
                            from =
                                shared.now - 7 * 24 * 60 * 60 * 1000
                        in
                        WaterChart.metrics
                            |> List.map
                                (\m ->
                                    Api.getJson
                                        ("/api/devices/" ++ id ++ "/readings?metric=" ++ m.metric ++ "&from=" ++ String.fromInt from ++ "&to=" ++ String.fromInt shared.now)
                                        (D.list (D.map2 Tuple.pair (D.field "timestamp" D.int) (D.field "value" D.float)))
                                        (WqLoaded id m.key)
                                )
                            |> Cmd.batch

                    Nothing ->
                        Cmd.none
                , []
                )

        WqLoaded id key res ->
            if Just id /= model.wqFor then
                ( model, Cmd.none, [] )

            else
                ( { model | wqHistory = Dict.insert key (Result.withDefault [] res) model.wqHistory }, Cmd.none, [] )

        WqToggle key ->
            ( { model
                | wqSelected =
                    if List.member key model.wqSelected then
                        List.filter (\k -> k /= key) model.wqSelected

                    else
                        model.wqSelected ++ [ key ]
              }
            , Cmd.none
            , []
            )

        OpenDevice ->
            ( model, Cmd.none, [ NavigateTo "/devices" ] )


sendCar : String -> String -> Model -> ( Model, Cmd Msg, List Effect )
sendCar id action model =
    ( { model | carBusy = Dict.insert id True model.carBusy, carError = Dict.remove id model.carError }
    , command id [ ( action, E.bool True ) ] (CarDone id action)
    , []
    )


sendDrawer : String -> String -> Model -> ( Model, Cmd Msg, List Effect )
sendDrawer id action model =
    ( { model | drawerBusy = True, drawerError = "" }
    , command id [ ( action, E.bool True ) ] (DrawerCarDone action)
    , []
    )


confirmed : String -> Model -> ( Model, Cmd Msg, List Effect )
confirmed id model =
    case String.split ":" id of
        [ "car", dev ] ->
            sendCar dev "unlock" model

        [ "drawer", dev ] ->
            sendDrawer dev "unlock" model

        [ "scene", dev ] ->
            ( model, command dev [ ( "unlock", E.bool True ) ] SceneDone, [] )

        _ ->
            ( model, Cmd.none, [] )



-- SUBSCRIPTIONS


subscriptions : Shared -> Model -> Sub Msg
subscriptions shared model =
    Sub.batch
        [ Ports.fromJs FromJs
        , Time.every (15 * 60 * 1000) (\_ -> WeatherTick)
        , if (snapshotOf shared).qualityId /= model.wqFor then
            Time.every 250 (\_ -> WqCheck)

          else
            Sub.none
        , case model.selected of
            Just _ ->
                Browser.Events.onKeyDown
                    (D.field "key" D.string
                        |> D.map
                            (\k ->
                                if k == "Escape" then
                                    Select Nothing

                                else
                                    NoOp
                            )
                    )

            Nothing ->
                Sub.none
        ]


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing



-- VIEW


view : Shared -> Model -> Html Msg
view shared model =
    let
        snapshot =
            snapshotOf shared

        alerts =
            Derive.deriveAlerts shared.devices shared.readings snapshot shared.now
    in
    div [ class "central", testid "central-dashboard" ]
        [ div [ class "central-inner" ]
            [ header [ class "central-head" ]
                [ div []
                    [ div [ class "central-eyebrow mono" ] [ text "SISTEMINHA · ONE VIEW" ]
                    , h1 [ class "central-title" ] [ text "Central Dashboard" ]
                    , div [ class "central-subline" ] [ text "Map-first live view of energy, water and every sensor on the property." ]
                    ]
                , div [ style "display" "flex", style "gap" "10px", style "align-items" "center" ]
                    [ span [ class "central-pill mono" ] [ text ("🕑 " ++ TimeFmt.hhmm shared.zone shared.now) ]
                    , span [ class "central-pill mono" ] [ span [ class "central-dot" ] [], text (" " ++ Derive.sensorLine shared.devices shared.now) ]
                    ]
                ]
            , Scene.view
                { snapshot = snapshot
                , readings = shared.readings
                , live = not (Dict.isEmpty shared.readings)
                , onLock = SceneLock
                , onUnlock = SceneUnlock
                }
            , if List.isEmpty alerts then
                text ""

              else
                div [ class "central-banner", testid "central-attention" ]
                    [ span [ class "central-banner-label mono" ] [ text "NEEDS ATTENTION" ]
                    , span [ class "central-banner-text" ] [ text (alerts |> List.map .text |> String.join " · ") ]
                    ]
            , Keyed.node "div" [ class "central-grid" ] (List.map (\key -> ( key, gadgetSlot shared model snapshot key )) model.order)
            ]
        , drawer shared model snapshot
        ]


gadgetSlot : Shared -> Model -> Snapshot -> String -> Html Msg
gadgetSlot shared model snapshot key =
    let
        gtitle =
            Layout.title key
    in
    section
        [ class
            ("central-gadget"
                ++ (if model.dragging == Just key then
                        " dragging"

                    else
                        ""
                   )
                ++ (if model.dragOver == Just key && model.dragging /= Just key then
                        " dragover"

                    else
                        ""
                   )
            )
        , attribute "style" ("--span: " ++ String.fromInt (Layout.span key))
        , testid ("gadget-slot-" ++ key)
        , attribute "data-gadget" key
        , preventDefaultOn "dragover" (D.succeed ( DragOver key, True ))
        , preventDefaultOn "drop" (D.succeed ( Drop key, True ))
        ]
        [ div [ class "gadget-handle" ]
            [ button [ title "Move up", attribute "aria-label" ("Move " ++ gtitle ++ " up"), onClick (Move key -1) ] [ text "▲" ]
            , button [ title "Move down", attribute "aria-label" ("Move " ++ gtitle ++ " down"), onClick (Move key 1) ] [ text "▼" ]
            , span
                [ class "grip"
                , attribute "role" "button"
                , attribute "aria-label" ("Drag " ++ gtitle)
                , title "Drag to rearrange"
                , attribute "draggable" "true"
                , testid ("gadget-grip-" ++ key)
                , Html.Events.on "dragstart" (D.succeed (DragStart key))
                , Html.Events.on "dragend" (D.succeed DragEnd)
                ]
                [ text "⠿" ]
            ]
        , renderGadget shared model snapshot key
        ]


renderGadget : Shared -> Model -> Snapshot -> String -> Html Msg
renderGadget shared model snapshot key =
    case key of
        "kpi" ->
            kpiStrip snapshot

        "map" ->
            PropertyMap.view snapshot (\k -> Select (Just k))

        "weather" ->
            weatherGadget model.weather

        "energy" ->
            energyBalance snapshot

        "health" ->
            deviceHealth shared.devices shared.now

        "controls" ->
            controlsGadget shared model

        "climate" ->
            climateGadget shared model

        "car" ->
            carGadget shared model

        "quality" ->
            qualityGadget shared model snapshot

        _ ->
            text ""



-- KPI strip


kpiStrip : Snapshot -> Html Msg
kpiStrip s =
    let
        w v =
            v |> Maybe.map (\x -> rnd x ++ " W") |> Maybe.withDefault "—"

        defs =
            [ ( "solar", ( "SOLAR", "#f5a623" ), ( w s.solarW, "PV generation" ) )
            , ( "inverter", ( "CONSUMPTION", "#ef6a5f" ), ( w s.consumptionW, "House load" ) )
            , ( "battery", ( "BATTERY", "#34d399" ), ( s.batterySoc |> Maybe.map (\x -> rnd x ++ "%") |> Maybe.withDefault "—", s.batteryState ) )
            , ( "grid", ( "GRID", "#60a5fa" ), ( w s.gridW, String.fromInt s.selfSufficiencyPct ++ "% self-supplied" ) )
            , ( "cistern"
              , ( "WATER STORED", "#38bdf8" )
              , ( s.tankPct |> Maybe.map (\x -> rnd x ++ "%") |> Maybe.withDefault "—"
                , s.tankDepth |> Maybe.map (\d -> rnd d ++ " cm depth") |> Maybe.withDefault "tank level"
                )
              )
            , ( "quality", ( "LAKE pH", "#a78bfa" ), ( s.ph |> Maybe.map (toFixed 1) |> Maybe.withDefault "—", "water quality" ) )
            ]
    in
    div [ class "central-panel central-panel-pad", testid "gadget-kpi" ]
        [ div [ class "kpi-strip" ]
            (defs
                |> List.map
                    (\( key, ( lbl, accent ), ( value, sub ) ) ->
                        button
                            [ class "kpi-tile"
                            , testid ("kpi-" ++ key)
                            , onClick (Select (Just key))
                            , attribute "style" ("--accent: " ++ accent ++ "; text-align: left;")
                            ]
                            [ div [ class "kpi-label mono" ] [ text lbl ]
                            , div [ class "kpi-value mono" ] [ text value ]
                            , div [ class "kpi-sub" ] [ text sub ]
                            ]
                    )
            )
        ]



-- Weather


weatherGadget : WeatherState -> Html Msg
weatherGadget state =
    div [ class "rail-card", testid "gadget-weather" ]
        (div [ class "central-panel-title", style "margin-bottom" "12px" ] [ text "WEATHER & SKY" ]
            :: (case state of
                    WLoading ->
                        [ div [ class "central-hint" ] [ text "Loading…" ] ]

                    WUnavailable ->
                        [ div [ class "central-hint" ] [ text "Set property coordinates to enable the forecast." ] ]

                    WLoaded wx ->
                        let
                            c =
                                wx.current

                            hhmm iso =
                                iso |> Maybe.map (String.slice 11 16) |> Maybe.withDefault "—"

                            tile l v =
                                div [ class "rail-tile" ] [ div [ class "rail-tile-l" ] [ text l ], div [ class "rail-tile-v mono" ] [ text v ] ]
                        in
                        [ div [ style "display" "flex", style "align-items" "center", style "gap" "12px", style "margin-bottom" "12px" ]
                            [ div [ style "font-size" "34px" ] [ text (Weather.weatherIcon (c |> Maybe.map .weathercode |> Maybe.withDefault 0)) ]
                            , div []
                                [ div [ class "mono", style "font-size" "28px", style "font-weight" "700" ]
                                    [ text (c |> Maybe.map (\x -> rnd x.temperature ++ "°C") |> Maybe.withDefault "—") ]
                                , div ([ class "central-hint" ] ++ (wx.storm |> Maybe.map (\st -> [ style "color" st.color ]) |> Maybe.withDefault []))
                                    [ text (wx.storm |> Maybe.map .label |> Maybe.withDefault "") ]
                                ]
                            ]
                        , div [ class "rail-sub" ]
                            [ tile "CLOUD" (c |> Maybe.map (\x -> rnd x.cloudCover ++ "%") |> Maybe.withDefault "—")
                            , tile "RAIN 24H" (toFixed 1 wx.rain24h ++ " mm")
                            , tile "SUNRISE" (hhmm wx.sunrise)
                            , tile "SUNSET" (hhmm wx.sunset)
                            ]
                        ]
               )
        )



-- Energy balance


bar : String -> Float -> Float -> String -> String -> Html Msg
bar lbl value mx color display =
    let
        pct =
            if mx > 0 then
                max 2 (min 100 (value / mx * 100))

            else
                2
    in
    div [ class "bal-row" ]
        [ div [ class "bal-label" ] [ text lbl ]
        , div [ class "bal-track" ] [ div [ class "bal-fill", style "width" (jsNum pct ++ "%"), style "background" color ] [] ]
        , div [ class "bal-value mono", style "color" color ] [ text display ]
        ]


energyBalance : Snapshot -> Html Msg
energyBalance s =
    let
        solar =
            Maybe.withDefault 0 s.solarW

        load =
            Maybe.withDefault 0 s.consumptionW

        grid =
            Maybe.withDefault 0 s.gridW

        batt =
            abs s.batteryFlowW

        mx =
            List.foldl max 1 [ solar, load, grid, batt ]

        ss =
            s.selfSufficiencyPct
    in
    div [ class "rail-card", testid "gadget-energy" ]
        [ div [ class "central-panel-title", style "margin-bottom" "14px" ] [ text "ENERGY BALANCE · NOW" ]
        , bar "Solar" solar mx "#f5a623" (rnd solar ++ " W")
        , bar "Consumption" load mx "#ef6a5f" (rnd load ++ " W")
        , bar "Grid" grid mx "#60a5fa" (rnd grid ++ " W")
        , bar
            (if s.batteryFlowW >= 0 then
                "Battery +"

             else
                "Battery −"
            )
            batt
            mx
            "#34d399"
            (rnd batt ++ " W")
        , div [ style "margin-top" "14px", style "padding-top" "14px", style "border-top" "1px solid #1c2a41" ]
            [ div [ class "bal-row", style "margin-bottom" "0" ]
                [ div [ class "bal-label", style "color" "#22d3ee" ] [ text "Self-sufficiency" ]
                , div [ class "bal-track" ] [ div [ class "bal-fill", style "width" (String.fromInt ss ++ "%"), style "background" "#22d3ee" ] [] ]
                , div [ class "bal-value mono", style "color" "#22d3ee" ] [ text (String.fromInt ss ++ "%") ]
                ]
            ]
        ]



-- Device health


deviceHealth : List Device -> Int -> Html Msg
deviceHealth devices now =
    let
        rows =
            devices
                |> List.filter .enabled
                |> List.map
                    (\d ->
                        let
                            stale =
                                d.lastSeen |> Maybe.map (\ls -> now - ls > Derive.staleMs) |> Maybe.withDefault False

                            mins =
                                d.lastSeen |> Maybe.map (\ls -> round (toFloat (now - ls) / 60000))
                        in
                        ( d, stale, mins )
                    )
                |> List.sortBy
                    (\( _, stale, _ ) ->
                        if stale then
                            0

                        else
                            1
                    )
    in
    div [ class "rail-card", testid "gadget-health" ]
        (div [ class "central-panel-title", style "margin-bottom" "8px" ] [ text "DEVICE HEALTH" ]
            :: (if List.isEmpty rows then
                    [ div [ class "central-hint" ] [ text "No devices." ] ]

                else
                    List.map
                        (\( d, stale, mins ) ->
                            div [ class "health-row" ]
                                [ span
                                    [ style "width" "8px"
                                    , style "height" "8px"
                                    , style "border-radius" "50%"
                                    , style "background"
                                        (if stale then
                                            "#ef6a5f"

                                         else
                                            "#34d399"
                                        )
                                    ]
                                    []
                                , div [ class "health-name" ] [ text d.name ]
                                , div [ class "health-meta mono" ]
                                    [ text
                                        (case mins of
                                            Nothing ->
                                                "—"

                                            Just m ->
                                                if stale then
                                                    String.fromInt m ++ "m stale"

                                                else
                                                    "live"
                                        )
                                    ]
                                ]
                        )
                        rows
               )
        )



-- Controls


metaSpan : String -> String -> Html Msg
metaSpan color txt =
    span [ style "color" color ] [ text txt ]


toggleButton : { on : Bool, name : String, tid : String, isDisabled : Bool, msg : Msg } -> Html Msg
toggleButton o =
    button
        [ class
            ("control-toggle"
                ++ (if o.on then
                        " on"

                    else
                        ""
                   )
            )
        , attribute "role" "switch"
        , attribute "aria-checked"
            (if o.on then
                "true"

             else
                "false"
            )
        , attribute "aria-label" ("Toggle " ++ o.name)
        , testid o.tid
        , disabled o.isDisabled
        , onClick o.msg
        ]
        [ span [ class "control-knob" ] [] ]


controlsGadget : Shared -> Model -> Html Msg
controlsGadget shared model =
    let
        items =
            Derive.findControllableDevices shared.devices shared.readings
    in
    div [ class "central-panel", testid "gadget-controls" ]
        [ div [ class "central-panel-head" ]
            [ div [ class "central-panel-title" ] [ text "CONTROLS" ]
            , div [ class "central-hint" ] [ text "Turn devices on / off" ]
            ]
        , div [ class "central-panel-pad" ]
            [ if List.isEmpty items then
                div [ class "central-hint" ] [ text "No controllable switches or plugs configured." ]

              else
                div [ class "controls-grid" ]
                    (items
                        |> List.map
                            (\d ->
                                let
                                    on =
                                        maybeOr d.on (Dict.get d.id model.ctrlOverride)

                                    reachable =
                                        d.reachable || Dict.member d.id model.ctrlOverride

                                    isOn =
                                        on == Just True

                                    busy =
                                        Dict.member d.id model.ctrlBusy
                                in
                                div [ class "control-row", testid ("control-" ++ d.id) ]
                                    [ span [ style "font-size" "18px" ]
                                        [ text
                                            (if isOn then
                                                "💡"

                                             else
                                                "🔌"
                                            )
                                        ]
                                    , div [ style "flex" "1", style "min-width" "0" ]
                                        [ div [ class "control-name" ] [ text d.name ]
                                        , div [ class "control-meta mono" ]
                                            [ case Dict.get d.id model.ctrlError of
                                                Just err ->
                                                    metaSpan "#ef6a5f" err

                                                Nothing ->
                                                    if not reachable then
                                                        metaSpan "#7f93b0" "offline · check connection"

                                                    else if isOn then
                                                        metaSpan "#34d399" "ON"

                                                    else
                                                        metaSpan "#7f93b0" "OFF"
                                            ]
                                        ]
                                    , toggleButton
                                        { on = isOn
                                        , name = d.name
                                        , tid = "control-toggle-" ++ d.id
                                        , isDisabled = busy || (not reachable && on == Nothing)
                                        , msg = ControlToggle d.id (not isOn)
                                        }
                                    ]
                            )
                    )
            ]
        ]



-- Climate


modeMeta : String -> ( String, String )
modeMeta m =
    case m of
        "auto" ->
            ( "Auto", "🅰" )

        "cool" ->
            ( "Cool", "❄️" )

        "dehumidify" ->
            ( "Dry", "💧" )

        "fan" ->
            ( "Fan", "🌀" )

        "heat" ->
            ( "Heat", "🔥" )

        _ ->
            ( m, "" )


climateGadget : Shared -> Model -> Html Msg
climateGadget shared model =
    let
        items =
            Derive.findClimateDevices shared.devices shared.readings
    in
    if List.isEmpty items then
        text ""

    else
        div [ class "central-panel", testid "gadget-climate" ]
            [ div [ class "central-panel-head" ]
                [ div [ class "central-panel-title" ] [ text "AIR CONDITIONING" ]
                , div [ class "central-hint" ] [ text "Power · temperature · mode" ]
                ]
            , div [ class "central-panel-pad" ]
                [ acAllRow shared model
                , acEditorView shared model
                , div [ style "display" "flex", style "flex-direction" "column", style "gap" "14px" ] (List.map (climateRow shared model) items)
                ]
            ]


{-| The AC presets: stored ones, else Work 22 / Sleep 16 in the page's language.
-}
acPresets : Shared -> Model -> List Preset
acPresets shared model =
    AcPresets.parsePresets model.acPresetsRaw
        [ { name = Shared.t shared "ac.preset.work", temp = 22 }
        , { name = Shared.t shared "ac.preset.sleep", temp = 16 }
        ]


reachableAcs : Shared -> List Derive.ClimateDevice
reachableAcs shared =
    Derive.findClimateDevices shared.devices shared.readings |> List.filter (\d -> d.reachable && not d.offline)


presetButton : String -> Bool -> Bool -> Msg -> Preset -> Html Msg
presetButton tid on isDisabled msg p =
    button
        [ type_ "button"
        , class
            ("ac-preset"
                ++ (if on then
                        " is-on"

                    else
                        ""
                   )
            )
        , testid tid
        , disabled isDisabled
        , onClick msg
        , attribute "aria-pressed"
            (if on then
                "true"

             else
                "false"
            )
        ]
        [ span [] [ text p.name ], b [] [ text (String.fromInt p.temp ++ "°") ] ]


{-| "All ACs": one tap sets every reachable AC to a preset; and the presets editor link.
-}
acAllRow : Shared -> Model -> Html Msg
acAllRow shared model =
    let
        reachable =
            reachableAcs shared
    in
    div [ class "ac-all", testid "climate-all" ]
        ((if List.length reachable > 1 then
            span [ class "ac-all-label" ] [ text (Shared.t shared "ac.all") ]
                :: List.indexedMap
                    (\i p ->
                        button [ type_ "button", class "ac-preset", testid ("climate-all-preset-" ++ String.fromInt i), onClick (AcAll p.temp) ]
                            [ span [] [ text p.name ], b [] [ text (String.fromInt p.temp ++ "°") ] ]
                    )
                    (acPresets shared model)

          else
            []
         )
            ++ [ span [ style "flex" "1" ] []
               , button [ type_ "button", class "ac-link", onClick AcEditToggle, testid "climate-edit-presets" ] [ text (Shared.t shared "ac.editPresets") ]
               ]
            ++ (if model.acAllNote /= "" then
                    [ span [ class "ac-all-note", attribute "role" "status", testid "climate-all-note", style "flex-basis" "100%" ] [ text model.acAllNote ] ]

                else
                    []
               )
        )


{-| Edit the shared presets: name + temperature rows.
-}
acEditorView : Shared -> Model -> Html Msg
acEditorView shared model =
    case model.acEditor of
        Nothing ->
            text ""

        Just rows ->
            let
                row i r =
                    let
                        si =
                            String.fromInt i
                    in
                    div [ class "ac-editor-row" ]
                        [ input [ attribute "aria-label" (Shared.t shared "ac.presetName"), value r.name, onInput (AcRowName i), testid ("ac-preset-name-" ++ si) ] []
                        , input
                            [ attribute "aria-label" (Shared.t shared "ac.typeLabel")
                            , type_ "number"
                            , Html.Attributes.min (String.fromInt AcPresets.tempMin)
                            , Html.Attributes.max (String.fromInt AcPresets.tempMax)
                            , value r.temp
                            , onInput (AcRowTemp i)
                            , testid ("ac-preset-temp-" ++ si)
                            , attribute "aria-invalid" (boolAttr (AcPresets.parseTemp r.temp == Nothing))
                            ]
                            []
                        , span [ class "ac-unit" ] [ text "°C" ]
                        , button [ type_ "button", class "ac-x", attribute "aria-label" (Shared.t shared "ac.removePreset"), onClick (AcRowRemove i), testid ("ac-preset-remove-" ++ si) ] [ text "×" ]
                        ]
            in
            div [ class "ac-editor", testid "ac-presets-editor" ]
                (List.indexedMap row rows
                    ++ [ div [ class "ac-editor-actions" ]
                            [ button [ type_ "button", class "ac-link", onClick AcRowAdd, testid "ac-preset-add" ] [ text ("+ " ++ Shared.t shared "ac.addPreset") ]
                            , span [ style "flex" "1" ] []
                            , button [ type_ "button", class "ac-link", onClick AcEditToggle ] [ text (Shared.t shared "ac.cancel") ]
                            , button [ type_ "button", class "ac-set", disabled (not (AcPresets.isEditorValid rows) || model.acEditorBusy), onClick AcEditorSave, testid "ac-preset-save" ] [ text (Shared.t shared "ac.save") ]
                            ]
                       ]
                    ++ (if model.acEditorError /= "" then
                            [ small [ class "ac-bad", attribute "role" "alert" ] [ text model.acEditorError ] ]

                        else
                            []
                       )
                )


setRow : Int -> (PresetRow -> PresetRow) -> Int -> PresetRow -> PresetRow
setRow i f j r =
    if j == i then
        f r

    else
        r


boolAttr : Bool -> String
boolAttr v =
    if v then
        "true"

    else
        "false"


{-| Preset buttons + a typed value: one command to reach any temperature.
-}
acTempPicker : Shared -> Model -> String -> Float -> Bool -> (Float -> Msg) -> Html Msg
acTempPicker shared model id current isDisabled setTo =
    let
        tid =
            "climate-" ++ id

        draft =
            Dict.get id model.acDrafts |> Maybe.withDefault ""

        typed =
            AcPresets.parseTemp draft

        bad =
            draft /= "" && typed == Nothing
    in
    div [ class "ac-picker", testid (tid ++ "-picker") ]
        [ div [ class "ac-presets" ]
            (acPresets shared model
                |> List.indexedMap
                    (\i p -> presetButton (tid ++ "-preset-" ++ String.fromInt i) (current == toFloat p.temp) isDisabled (setTo (toFloat p.temp)) p)
            )
        , form [ class "ac-type", onSubmit (AcSubmit id) ]
            ([ label []
                [ span [ class "ac-sr" ] [ text (Shared.t shared "ac.typeLabel") ]
                , input
                    [ type_ "number"
                    , attribute "inputmode" "numeric"
                    , Html.Attributes.min (String.fromInt AcPresets.tempMin)
                    , Html.Attributes.max (String.fromInt AcPresets.tempMax)
                    , step "1"
                    , placeholder (jsNum current)
                    , value draft
                    , disabled isDisabled
                    , onInput (AcDraft id)
                    , testid (tid ++ "-input")
                    , attribute "aria-invalid" (boolAttr bad)
                    ]
                    []
                ]
             , span [ class "ac-unit" ] [ text "°C" ]
             , button [ type_ "submit", class "ac-set", disabled (isDisabled || typed == Nothing), testid (tid ++ "-set") ] [ text (Shared.t shared "ac.set") ]
             ]
                ++ (if bad then
                        [ small [ class "ac-bad" ] [ text (Shared.tv shared "ac.range" [ ( "min", String.fromInt AcPresets.tempMin ), ( "max", String.fromInt AcPresets.tempMax ) ]) ] ]

                    else
                        []
                   )
            )
        ]


climateRow : Shared -> Model -> Derive.ClimateDevice -> Html Msg
climateRow shared model d =
    let
        o =
            Dict.get d.id model.climateOvr |> Maybe.withDefault noOvr

        on =
            o.on |> maybeOr d.on |> Maybe.withDefault False

        modeIdx =
            o.mode |> maybeOr (Maybe.map round d.mode)

        modeName =
            modeIdx |> Maybe.andThen (\i -> List.drop i acModes |> List.head)

        setTemp =
            o.setTemp |> maybeOr d.setTemp |> Maybe.withDefault 24

        busy =
            Dict.member d.id model.climateBusy

        setTo t =
            let
                c =
                    min 31 (max 16 t)
            in
            ClimateSend d.id "temp" (E.float c) { noOvr | setTemp = Just c }

        stepBtn tid lbl msg =
            button [ class "dm-btn", testid tid, disabled (busy || d.offline), onClick msg, style "width" "40px", style "font-size" "20px", style "line-height" "1" ] [ text lbl ]
    in
    div [ testid ("climate-" ++ d.id), style "border-top" "1px solid var(--border, rgba(127,147,176,0.2))", style "padding-top" "10px" ]
        [ div [ style "display" "flex", style "align-items" "center", style "gap" "10px" ]
            [ span [ style "font-size" "18px" ]
                [ text
                    (if on then
                        "❄️"

                     else
                        "🌡️"
                    )
                ]
            , div [ style "flex" "1", style "min-width" "0" ]
                [ div [ class "control-name" ] [ text d.name ]
                , div [ class "control-meta mono" ]
                    [ case Dict.get d.id model.climateError of
                        Just err ->
                            metaSpan "#ef6a5f" err

                        Nothing ->
                            if not d.reachable then
                                span [ testid ("climate-offline-" ++ d.id), style "color" "#7f93b0" ] [ text "offline" ]

                            else
                                metaSpan
                                    (if on then
                                        "#34d399"

                                     else
                                        "#7f93b0"
                                    )
                                    ((if on then
                                        "ON"

                                      else
                                        "OFF"
                                     )
                                        ++ (d.roomTemp |> Maybe.map (\r -> " · room " ++ jsNum r ++ "°C") |> Maybe.withDefault "")
                                        ++ (modeName |> Maybe.map (\m -> " · " ++ Tuple.first (modeMeta m)) |> Maybe.withDefault "")
                                    )
                    ]
                ]
            , toggleButton
                { on = on
                , name = d.name
                , tid = "climate-power-" ++ d.id
                , isDisabled = busy || d.offline
                , msg = ClimateSend d.id "power" (E.bool (not on)) { noOvr | on = Just (not on) }
                }
            ]
        , div [ style "display" "flex", style "align-items" "center", style "gap" "12px", style "margin-top" "10px" ]
            [ stepBtn ("climate-temp-down-" ++ d.id) "−" (setTo (setTemp - 1))
            , div [ style "min-width" "92px", style "text-align" "center" ]
                [ span [ testid ("climate-settemp-" ++ d.id), style "font-size" "26px", style "font-weight" "700" ] [ text (jsNum setTemp ++ "°C") ]
                , div [ class "control-meta mono" ] [ text "target" ]
                ]
            , stepBtn ("climate-temp-up-" ++ d.id) "+" (setTo (setTemp + 1))
            ]
        , acTempPicker shared model d.id setTemp (busy || d.offline) setTo
        , div [ style "display" "flex", style "gap" "6px", style "margin-top" "10px", style "flex-wrap" "wrap" ]
            (acModes
                |> List.indexedMap
                    (\i m ->
                        let
                            ( lbl, icon ) =
                                modeMeta m
                        in
                        button
                            [ class
                                ("dm-btn dm-btn-sm"
                                    ++ (if modeName == Just m then
                                            " dm-btn-primary"

                                        else
                                            ""
                                       )
                                )
                            , testid ("climate-mode-" ++ d.id ++ "-" ++ m)
                            , disabled (busy || d.offline)
                            , onClick (ClimateSend d.id "mode" (E.string m) { noOvr | mode = Just i })
                            , title lbl
                            ]
                            [ text (icon ++ " " ++ lbl) ]
                    )
            )
        ]



-- Car


lockText : Maybe Bool -> String -> String
lockText locked unknown =
    case locked of
        Just True ->
            "🔒 Locked"

        Just False ->
            "🔓 Unlocked"

        Nothing ->
            unknown


carGadget : Shared -> Model -> Html Msg
carGadget shared model =
    let
        items =
            Derive.findCarDevices shared.devices shared.readings
    in
    if List.isEmpty items then
        text ""

    else
        div [ class "central-panel", testid "gadget-car" ]
            [ div [ class "central-panel-head" ]
                [ div [ class "central-panel-title" ] [ text "CAR" ]
                , div [ class "central-hint" ] [ text "Battery · range · lock" ]
                ]
            , div [ class "central-panel-pad" ]
                [ div [ style "display" "flex", style "flex-direction" "column", style "gap" "14px" ] (List.map (carRow model) items) ]
            ]


carRow : Model -> Derive.CarDevice -> Html Msg
carRow model d =
    let
        locked =
            maybeOr d.locked (Dict.get d.id model.carOvr)

        busy =
            Dict.member d.id model.carBusy

        stat tid big fs weight lbl =
            div []
                [ span ([ style "font-size" fs, style "font-weight" weight ] ++ (if tid == "" then [] else [ testid tid ])) [ text big ]
                , div [ class "control-meta mono" ] [ text lbl ]
                ]

        lockBtn action lbl active =
            button
                [ class
                    ("dm-btn"
                        ++ (if active then
                                " dm-btn-primary"

                            else
                                ""
                           )
                    )
                , testid ("car-" ++ action ++ "-" ++ d.id)
                , disabled busy
                , onClick (CarAction d.id action)
                ]
                [ text lbl ]
    in
    div [ testid ("car-" ++ d.id), style "border-top" "1px solid var(--border, rgba(127,147,176,0.2))", style "padding-top" "10px" ]
        [ div [ style "display" "flex", style "align-items" "center", style "gap" "10px" ]
            [ span [ style "font-size" "18px" ] [ text "🚗" ]
            , div [ style "flex" "1", style "min-width" "0" ]
                [ div [ class "control-name" ] [ text d.name ]
                , div [ class "control-meta mono" ]
                    [ case Dict.get d.id model.carError of
                        Just err ->
                            metaSpan "#ef6a5f" err

                        Nothing ->
                            if not d.reachable then
                                metaSpan "#7f93b0" "offline"

                            else
                                metaSpan
                                    (if locked == Just False then
                                        "#f0a742"

                                     else
                                        "#34d399"
                                    )
                                    (lockText locked "lock unknown")
                    ]
                ]
            ]
        , div [ style "display" "flex", style "align-items" "baseline", style "gap" "16px", style "margin-top" "10px" ]
            ([ stat ("car-soc-" ++ d.id) (d.soc |> Maybe.map (\s -> jsNum s ++ "%") |> Maybe.withDefault "—") "30px" "700" "battery"
             , stat ("car-range-" ++ d.id) (d.range |> Maybe.map (\r -> jsNum r ++ " km") |> Maybe.withDefault "—") "22px" "600" "range"
             ]
                ++ (case d.fuel of
                        Just f ->
                            [ stat "" (jsNum f ++ "%") "22px" "600" "fuel" ]

                        Nothing ->
                            []
                   )
            )
        , div [ style "display" "flex", style "gap" "8px", style "margin-top" "12px" ]
            [ lockBtn "lock" "🔒 Lock" (locked == Just True)
            , lockBtn "unlock" "🔓 Unlock" (locked == Just False)
            ]
        ]



-- Water quality


qualityGadget : Shared -> Model -> Snapshot -> Html Msg
qualityGadget shared model snapshot =
    let
        latest m =
            snapshot.qualityId |> Maybe.andThen (\q -> Api.metric q m shared.readings) |> Maybe.map .value
    in
    div [ class "central-panel", testid "gadget-quality" ]
        [ div [ class "central-panel-head" ]
            [ div [ class "central-panel-title" ] [ text "WATER QUALITY" ]
            , div [ class "central-hint" ]
                [ text
                    (case snapshot.qualityId of
                        Just _ ->
                            "Last 7 days · lake probe"

                        Nothing ->
                            "No quality probe linked"
                    )
                ]
            ]
        , div [ class "central-panel-pad" ]
            [ div [ class "wq-tiles" ]
                (WaterChart.metrics
                    |> List.map
                        (\m ->
                            div [ class "wq-tile" ]
                                [ div [ class "rail-tile-l" ] [ text m.label ]
                                , div [ class "rail-tile-v mono", style "color" m.color ] [ text (latest m.metric |> Maybe.map (toFixed m.decimals) |> Maybe.withDefault "—") ]
                                , div [ class "central-hint", style "font-size" "10px" ] [ text m.unit ]
                                ]
                        )
                )
            , case snapshot.qualityId of
                Just q ->
                    WaterChart.view
                        { moduleId = "central-" ++ q
                        , history = model.wqHistory
                        , selected = model.wqSelected
                        , onToggle = WqToggle
                        , zone = shared.zone
                        , emptyText = "No water-quality history yet."
                        }

                Nothing ->
                    div [ class "central-hint" ] [ text "Link a 5-in-1 water tester to see the trend chart." ]
            ]
        ]



-- Detail drawer


type alias DomainMeta =
    { kicker : String
    , title : String
    , accent : String
    , value : String
    , deviceId : Maybe String
    , metrics : List String
    }


domainMeta : Snapshot -> String -> DomainMeta
domainMeta s key =
    let
        w v =
            v |> Maybe.map (\x -> rnd x ++ " W") |> Maybe.withDefault "—"

        pctOf v =
            v |> Maybe.map (\x -> rnd x ++ "%") |> Maybe.withDefault "—"
    in
    case key of
        "solar" ->
            DomainMeta "ENERGY · GENERATION" "Solar array" "#f5a623" (w s.solarW) s.primaryId [ "pv_power", "pv_voltage", "pv_current" ]

        "inverter" ->
            DomainMeta "ENERGY · LOAD" "Inverter & load" "#ef6a5f" (w s.consumptionW) s.primaryId [ "ac_output_power", "load_power" ]

        "battery" ->
            DomainMeta "ENERGY · STORAGE" "Battery bank" "#34d399" (pctOf s.batterySoc) s.primaryId [ "battery_soc", "battery_voltage", "battery_charge_power", "battery_discharge_power" ]

        "grid" ->
            DomainMeta "ENERGY · GRID" "Grid interchange" "#60a5fa" (w s.gridW) s.primaryId [ "grid_input_power", "grid_meter_power" ]

        "cistern" ->
            DomainMeta "WATER · STORAGE" "Cistern & tank" "#38bdf8" (pctOf s.tankPct) s.tankId [ "water_level", "water_depth" ]

        "lake" ->
            DomainMeta "WATER · LAKE" "Tilápia lake" "#22d3ee" (s.tankDepth |> Maybe.map (\d -> rnd d ++ " cm") |> Maybe.withDefault "live") (maybeOr s.qualityId s.tankId) [ "water_depth", "water_temperature" ]

        "quality" ->
            DomainMeta "WATER · QUALITY" "Quality probe" "#a78bfa" (s.ph |> Maybe.map (\p -> "pH " ++ toFixed 1 p) |> Maybe.withDefault "—") s.qualityId [ "water_ph", "water_temperature", "water_tds", "water_ec", "water_orp", "water_dissolved_oxygen" ]

        _ ->
            DomainMeta "MOBILITY · CAR" "Car" "#9b8cff" (s.carSoc |> Maybe.map (\c -> jsNum c ++ "%") |> Maybe.withDefault "—") s.carId [ "car_soc", "car_range", "car_fuel" ]


metricLabel : String -> String
metricLabel m =
    Dict.get m
        (Dict.fromList
            [ ( "pv_power", "PV power" )
            , ( "pv_voltage", "PV voltage" )
            , ( "pv_current", "PV current" )
            , ( "ac_output_power", "AC output" )
            , ( "load_power", "Load power" )
            , ( "battery_soc", "State of charge" )
            , ( "battery_voltage", "Battery voltage" )
            , ( "battery_charge_power", "Charge power" )
            , ( "battery_discharge_power", "Discharge power" )
            , ( "grid_input_power", "Grid draw" )
            , ( "grid_meter_power", "Grid meter" )
            , ( "water_level", "Level" )
            , ( "water_depth", "Depth" )
            , ( "water_ph", "pH" )
            , ( "water_temperature", "Temperature" )
            , ( "water_tds", "TDS" )
            , ( "water_ec", "EC" )
            , ( "water_orp", "ORP" )
            , ( "water_dissolved_oxygen", "Dissolved O₂" )
            ]
        )
        |> Maybe.withDefault m


drawer : Shared -> Model -> Snapshot -> Html Msg
drawer shared model snapshot =
    case model.selected of
        Nothing ->
            text ""

        Just sel ->
            let
                meta =
                    domainMeta snapshot sel

                devReadings =
                    meta.deviceId |> Maybe.andThen (\id -> Dict.get id shared.readings)

                readingText m =
                    case devReadings |> Maybe.andThen (Dict.get m) of
                        Just r ->
                            jsNum r.value
                                ++ (case r.unit of
                                        Just u ->
                                            if u == "" then
                                                ""

                                            else
                                                " " ++ u

                                        Nothing ->
                                            ""
                                   )

                        Nothing ->
                            "—"
            in
            div []
                [ div [ class "central-drawer-overlay", onClick (Select Nothing), testid "central-drawer-overlay" ] []
                , aside [ class "central-drawer", testid "central-drawer", attribute "role" "dialog", attribute "aria-label" meta.title ]
                    ([ button [ class "drawer-close", onClick (Select Nothing), attribute "aria-label" "Close" ] [ text "×" ]
                     , div [ class "drawer-kicker mono" ] [ text meta.kicker ]
                     , div [ class "drawer-title" ] [ text meta.title ]
                     , div [ class "drawer-value mono", style "color" meta.accent ] [ text meta.value ]
                     ]
                        ++ (if sel == "car" then
                                carPanel model snapshot

                            else
                                [ div [ class "drawer-card" ]
                                    (List.map
                                        (\m ->
                                            div [ class "drawer-list-row" ]
                                                [ span [ style "color" "#8296b3" ] [ text (metricLabel m) ]
                                                , span [ class "mono" ] [ text (readingText m) ]
                                                ]
                                        )
                                        meta.metrics
                                        ++ (case devReadings of
                                                Nothing ->
                                                    [ div [ class "central-hint", style "padding-top" "8px" ] [ text "No live device linked to this domain yet." ] ]

                                                Just _ ->
                                                    []
                                           )
                                    )
                                , case meta.deviceId of
                                    Just _ ->
                                        div [ class "drawer-actions" ]
                                            [ button [ class "drawer-btn-primary", onClick OpenDevice ] [ text "Open device" ]
                                            , button [ class "drawer-btn-ghost", onClick (Select Nothing) ] [ text "Close" ]
                                            ]

                                    Nothing ->
                                        text ""
                                ]
                           )
                    )
                ]


carPanel : Model -> Snapshot -> List (Html Msg)
carPanel model s =
    let
        locked =
            Maybe.withDefault s.carLocked model.drawerLocked

        id =
            Maybe.withDefault "" s.carId

        row lbl v =
            div [ class "drawer-list-row" ] [ span [ style "color" "#8296b3" ] [ text lbl ], span [ class "mono" ] [ text v ] ]
    in
    [ div [ class "drawer-card" ]
        ([ row "Battery" (s.carSoc |> Maybe.map (\c -> jsNum c ++ " %") |> Maybe.withDefault "—")
         , row "Range" (s.carRange |> Maybe.map (\r -> jsNum r ++ " km") |> Maybe.withDefault "—")
         , row "Fuel" (s.carFuel |> Maybe.map (\f -> jsNum f ++ " %") |> Maybe.withDefault "—")
         , row "Lock" (lockText locked "unknown")
         ]
            ++ (if model.drawerError /= "" then
                    [ div [ style "color" "#ef6a5f", style "padding-top" "8px" ] [ text model.drawerError ] ]

                else
                    []
               )
        )
    , div [ class "drawer-actions" ]
        [ button [ class "drawer-btn-primary", testid ("car-lock-" ++ id), disabled model.drawerBusy, onClick (DrawerCar "lock") ] [ text "🔒 Lock" ]
        , button [ class "drawer-btn-ghost", testid ("car-unlock-" ++ id), disabled model.drawerBusy, onClick (DrawerCar "unlock") ] [ text "🔓 Unlock" ]
        , button [ class "drawer-btn-ghost", onClick (Select Nothing) ] [ text "Close" ]
        ]
    ]
