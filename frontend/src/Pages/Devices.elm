module Pages.Devices exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| /devices: every device, the manual form, discovery, the Tuya bridge and
servers panels (React components/DeviceManager.tsx).
-}

import Api exposing (Device)
import Dict exposing (Dict)
import Html exposing (Html, a, button, div, label, optgroup, option, p, select, span, strong, text)
import Html.Attributes exposing (attribute, checked, class, disabled, href, placeholder, selected, step, style, type_, value)
import Html.Events exposing (on, onCheck, onClick, onInput)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Devices.BatteryPresets as Presets
import Pages.Devices.Discovery as Discovery
import Pages.Devices.Form as Form exposing (Form)
import Pages.Devices.Panels as Panels
import Ports
import Process
import Shared exposing (Effect(..), Event, Shared, testid)
import Task exposing (Task)
import Time
import TimeFmt
import Ui.DeviceActions as DA
import Url


type View
    = List
    | FormView
    | Discover


type Editing
    = New
    | Existing String


type alias TestResult =
    { ok : Bool, message : String }


type alias Model =
    { devices : List Device
    , view : View
    , editing : Maybe Editing
    , form : Form
    , saving : Bool
    , testing : Bool
    , testResult : Maybe TestResult
    , error : String
    , wizardAvailable : Bool
    , library : Dict String String
    , actions : DA.Model
    , bridge : Panels.BridgeState
    , servers : Panels.ServersState
    , discovery : Discovery.Model
    , pendingPreset : Maybe String
    , pendingDelete : Maybe String

    -- Payback per counted device, for the row badge ("💰 62% paid").
    , payback : Dict String { pct : Float, paid : Bool }
    , currency : String
    }


type Msg
    = DevicesLoaded (Result Http.Error (List Device))
    | ProvidersLoaded (Result Http.Error Bool)
    | LibraryLoaded (Result Http.Error (List ( String, String )))
    | DropManualFlag
    | ShowDiscover
    | OpenNew
    | OpenEdit String
    | Cancel
    | SetField String String
    | SetType String
    | SetConnectionType String
    | ToggleEnabled
    | ToggleRole
    | SetPaybackEnabled Bool
    | PaybackLoaded (Result Http.Error ( String, List ( String, { pct : Float, paid : Bool } ) ))
    | PickPreset String
    | VsocVoltage Int String
    | VsocSoc Int String
    | VsocRemove Int
    | VsocAdd
    | Confirmed ( String, Bool )
    | Save
    | Saved (Result Http.Error ())
    | Delete String
    | Deleted String (Result Http.Error ())
    | TestConnection
    | Tested (Result Http.Error D.Value)
    | OpenActions String
    | GoWizard
    | ActionsMsg DA.Msg
    | BridgeMsg Panels.BridgeMsg
    | ServersMsg Panels.ServersMsg
    | DiscoveryMsg Discovery.Msg
    | ServersPoll


{-| GET with retries on transient failures (network, 5xx, 429): 250 ms, then 750 ms.
-}
getRetrying : String -> D.Decoder a -> Task Http.Error a
getRetrying url decoder =
    let
        attempt =
            Http.task
                { method = "GET"
                , headers = []
                , url = url
                , body = Http.emptyBody
                , resolver =
                    Http.stringResolver
                        (\resp ->
                            case resp of
                                Http.GoodStatus_ _ body ->
                                    D.decodeString decoder body |> Result.mapError (D.errorToString >> Http.BadBody)

                                Http.BadStatus_ meta _ ->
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

        transient e =
            case e of
                Http.BadStatus s ->
                    s >= 500 || s == 429

                Http.NetworkError ->
                    True

                Http.Timeout ->
                    True

                _ ->
                    False

        go delays =
            attempt
                |> Task.onError
                    (\e ->
                        case delays of
                            d :: rest ->
                                if transient e then
                                    Process.sleep d |> Task.andThen (\_ -> go rest)

                                else
                                    Task.fail e

                            [] ->
                                Task.fail e
                    )
    in
    go [ 250, 750 ]


loadDevices : Cmd Msg
loadDevices =
    getRetrying "/api/devices" Api.devicesDecoder |> Task.attempt DevicesLoaded


providersDecoder : D.Decoder Bool
providersDecoder =
    D.field "providers" (D.list (D.oneOf [ D.field "available" D.bool, D.succeed False ])) |> D.map (List.any identity)


libraryDecoder : D.Decoder (List ( String, String ))
libraryDecoder =
    D.list
        (D.map2 Tuple.pair
            (D.oneOf [ D.field "deviceId" (D.nullable D.string) |> D.map (Maybe.withDefault ""), D.succeed "" ])
            (D.field "id" (D.oneOf [ D.string, D.map String.fromInt D.int ]))
        )


hasManualFlag : Shared -> Bool
hasManualFlag shared =
    shared.url.query |> Maybe.map (String.split "&" >> List.member "manual=1") |> Maybe.withDefault False


{-| `/devices?edit=<id>`: the Payback page's "Edit" and "Count for payback" open that device's form.
-}
editFlag : Shared -> Maybe String
editFlag shared =
    shared.url.query
        |> Maybe.withDefault ""
        |> String.split "&"
        |> List.filter (String.startsWith "edit=")
        |> List.head
        |> Maybe.andThen (String.dropLeft 5 >> Url.percentDecode)
        |> Maybe.andThen
            (\id ->
                if id == "" then
                    Nothing

                else
                    Just id
            )


{-| The currency and, per counted device, how much of it the savings have paid.
-}
paybackDecoder : D.Decoder ( String, List ( String, { pct : Float, paid : Bool } ) )
paybackDecoder =
    D.map2 Tuple.pair
        (D.oneOf [ D.field "currency" D.string, D.succeed "R$" ])
        (D.field "items"
            (D.list
                (D.map3 (\id pct paidOff -> ( id, { pct = pct, paid = paidOff /= Nothing } ))
                    (D.field "deviceId" D.string)
                    (D.oneOf [ D.field "pct" D.float, D.succeed 0 ])
                    (D.oneOf [ D.field "paidOffDate" (D.nullable D.string), D.succeed Nothing ])
                )
            )
        )


loadPayback : Cmd Msg
loadPayback =
    Api.getJson "/api/payback" paybackDecoder PaybackLoaded


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        ( bridge, bridgeCmd ) =
            Panels.initBridge

        ( servers, serversCmd ) =
            Panels.initServers

        manual =
            hasManualFlag shared

        base =
            { devices = []
            , view = List
            , editing = Nothing
            , form = Form.empty
            , saving = False
            , testing = False
            , testResult = Nothing
            , error = ""
            , wizardAvailable = False
            , library = Dict.empty
            , actions = DA.init
            , bridge = bridge
            , servers = servers
            , discovery = Discovery.init
            , pendingPreset = Nothing
            , pendingDelete = Nothing
            , payback = Dict.empty
            , currency = "R$"
            }
    in
    ( if manual then
        { base | view = FormView, editing = Just New }

      else
        base
    , Cmd.batch
        [ loadDevices
        , Api.getJson "/api/onboarding/providers" providersDecoder ProvidersLoaded
        , Api.getJson "/api/library/items" libraryDecoder LibraryLoaded
        , loadPayback
        , Cmd.map BridgeMsg bridgeCmd
        , Cmd.map ServersMsg serversCmd
        , if manual then
            Task.succeed () |> Task.perform (\_ -> DropManualFlag)

          else
            Cmd.none
        ]
    )


confirmPreset : String
confirmPreset =
    "devices:preset"


confirmDelete : String
confirmDelete =
    "devices:delete"


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    let
        form =
            model.form

        just m =
            ( m, Cmd.none, [] )

        mapVsoc i fn =
            List.indexedMap
                (\j pair ->
                    if i == j then
                        fn pair

                    else
                        pair
                )
                form.vsoc
    in
    case msg of
        DevicesLoaded (Ok ds) ->
            let
                loaded =
                    { model | devices = ds }
            in
            case editFlag shared |> Maybe.andThen (\id -> List.filter (\d -> d.id == id) ds |> List.head) of
                Just d ->
                    -- Asked for by the address: open that device's form once, and tidy the address.
                    if model.view == List then
                        ( { loaded | form = Form.fromDevice d, editing = Just (Existing d.id), view = FormView, error = "" }, Cmd.none, [ ReloadReadings, ReplaceUrl "/devices" ] )

                    else
                        ( loaded, Cmd.none, [ ReloadReadings ] )

                Nothing ->
                    ( loaded, Cmd.none, [ ReloadReadings ] )

        DevicesLoaded (Err _) ->
            just model

        ProvidersLoaded r ->
            just { model | wizardAvailable = Result.withDefault False r }

        LibraryLoaded r ->
            just { model | library = Result.withDefault [] r |> List.filter (\( d, _ ) -> d /= "") |> Dict.fromList }

        DropManualFlag ->
            ( model, Cmd.none, [ ReplaceUrl "/devices" ] )

        ShowDiscover ->
            just { model | view = Discover }

        OpenNew ->
            just { model | form = Form.empty, editing = Just New, view = FormView, error = "" }

        OpenEdit id ->
            case List.filter (\d -> d.id == id) model.devices |> List.head of
                Just d ->
                    just { model | form = Form.fromDevice d, editing = Just (Existing id), view = FormView, error = "" }

                Nothing ->
                    just model

        Cancel ->
            just { model | view = List, editing = Nothing, error = "", testResult = Nothing }

        SetField k v ->
            just { model | form = Form.set k v form }

        SetType v ->
            just { model | form = Form.set "type" v form }

        SetConnectionType v ->
            let
                f1 =
                    Form.set "felicity_connectionType" v form
            in
            just
                { model
                    | form =
                        if v == "solarman_v5" then
                            Form.set "felicity_port" "8899" f1

                        else if v == "modbus_tcp" then
                            Form.set "felicity_port" "502" f1

                        else
                            f1
                }

        ToggleEnabled ->
            just { model | form = { form | enabled = not form.enabled } }

        ToggleRole ->
            just { model | form = { form | roleBattery = not form.roleBattery } }

        SetPaybackEnabled yes ->
            just { model | form = { form | paybackEnabled = yes } }

        PaybackLoaded (Ok ( currency, items )) ->
            just { model | payback = Dict.fromList items, currency = currency }

        PaybackLoaded (Err _) ->
            just model

        PickPreset id ->
            if id /= "" && not (List.isEmpty form.vsoc) then
                ( { model | pendingPreset = Just id }, Ports.confirmDialog ( confirmPreset, "This will overwrite the current voltage→SOC map. Continue?" ), [] )

            else
                just { model | form = Form.applyPreset id form }

        VsocVoltage i v ->
            just { model | form = { form | vsoc = mapVsoc i (\( _, s ) -> ( v, s )) } }

        VsocSoc i v ->
            just { model | form = { form | vsoc = mapVsoc i (\( a, _ ) -> ( a, v )) } }

        VsocRemove i ->
            just { model | form = { form | vsoc = List.indexedMap Tuple.pair form.vsoc |> List.filter (\( j, _ ) -> j /= i) |> List.map Tuple.second } }

        VsocAdd ->
            just { model | form = { form | vsoc = form.vsoc ++ [ ( "", "" ) ] } }

        Confirmed ( id, yes ) ->
            if id == confirmPreset then
                case model.pendingPreset of
                    Just p ->
                        just
                            { model
                                | pendingPreset = Nothing
                                , form =
                                    if yes then
                                        Form.applyPreset p form

                                    else
                                        form
                            }

                    Nothing ->
                        just model

            else if id == confirmDelete then
                case ( model.pendingDelete, yes ) of
                    ( Just devId, True ) ->
                        ( { model | pendingDelete = Nothing }
                        , Api.request "DELETE" ("/api/devices/" ++ devId) Http.emptyBody (D.succeed ()) (Deleted devId)
                        , []
                        )

                    _ ->
                        just { model | pendingDelete = Nothing }

            else
                just model

        Save ->
            let
                isNew =
                    model.editing == Just New
            in
            case
                Form.validate isNew { jbdInvalid = Shared.t shared "devices.jbd.addressInvalid", paybackNeeds = Shared.t shared "devices.payback.needs" } form
                    |> Maybe.map
                        (\e ->
                            if e == Form.unipowerHostInvalid then
                                Shared.t shared e

                            else
                                e
                        )
            of
                Just problem ->
                    just { model | error = problem }

                Nothing ->
                    let
                        existingMeta =
                            case model.editing of
                                Just (Existing id) ->
                                    List.filter (\d -> d.id == id) model.devices |> List.head |> Maybe.map .metadata |> Maybe.withDefault E.null

                                _ ->
                                    E.null

                        body =
                            Form.payload isNew existingMeta (Form.defaultPaybackOrder model.devices form)

                        req =
                            case model.editing of
                                Just (Existing id) ->
                                    Api.sendJson "PUT" ("/api/devices/" ++ id) body (D.succeed ()) Saved

                                _ ->
                                    Api.sendJson "POST" "/api/devices" body (D.succeed ()) Saved
                    in
                    ( { model | saving = True, error = "" }, req, [] )

        Saved (Ok ()) ->
            ( { model | saving = False, view = List, editing = Nothing }, Cmd.batch [ loadDevices, loadPayback ], [ ReloadDevices ] )

        Saved (Err e) ->
            just { model | saving = False, error = failText "Failed to save" e }

        Delete id ->
            ( { model | pendingDelete = Just id }, Ports.confirmDialog ( confirmDelete, "Delete this device?" ), [] )

        Deleted id (Ok ()) ->
            ( if model.editing == Just (Existing id) then
                { model | view = List, editing = Nothing }

              else
                model
            , loadDevices
            , [ ReloadDevices ]
            )

        Deleted _ (Err e) ->
            just { model | error = failText "Failed to delete" e }

        TestConnection ->
            case model.editing of
                Just (Existing id) ->
                    ( { model | testing = True, testResult = Nothing, error = "" }
                    , Api.sendJson "POST" ("/api/devices/" ++ id ++ "/test-connection") (E.object []) D.value Tested
                    , []
                    )

                _ ->
                    just model

        Tested (Ok r) ->
            let
                fieldOf k =
                    D.decodeValue (D.field k (D.oneOf [ D.string, D.map String.fromFloat D.float ])) r |> Result.toMaybe

                nonEmpty s =
                    if s == "" then
                        Nothing

                    else
                        Just s

                message =
                    if Form.get "type" form == "intelbras_camera" then
                        let
                            who =
                                List.filterMap identity [ fieldOf "manufacturer", fieldOf "model" ] |> List.filter ((/=) "") |> String.join " "
                        in
                        "Connected! "
                            ++ Maybe.withDefault "ONVIF camera" (nonEmpty who)
                            ++ " · serial "
                            ++ (fieldOf "serial" |> Maybe.andThen nonEmpty |> Maybe.withDefault "?")
                            ++ " · "
                            ++ (fieldOf "streamUri" |> Maybe.withDefault "")

                    else
                        "Connected! User: " ++ (fieldOf "userName" |> Maybe.withDefault "undefined") ++ ", Plants: " ++ (fieldOf "plantCount" |> Maybe.withDefault "undefined")
            in
            just { model | testing = False, testResult = Just { ok = True, message = message } }

        Tested (Err e) ->
            just { model | testing = False, testResult = Just { ok = False, message = failText "Connection test failed" e } }

        OpenActions id ->
            just { model | actions = DA.open id model.actions }

        GoWizard ->
            ( model, Cmd.none, [ NavigateTo "/devices/add" ] )

        ActionsMsg m ->
            let
                ( a, c, effs ) =
                    DA.update shared m model.actions
            in
            ( { model | actions = a }, Cmd.map ActionsMsg c, effs )

        BridgeMsg m ->
            let
                ( b, c ) =
                    Panels.updateBridge m model.bridge
            in
            ( { model | bridge = b }, Cmd.map BridgeMsg c, [] )

        ServersMsg m ->
            let
                ( s, c, edit ) =
                    Panels.updateServers m model.servers

                m2 =
                    { model | servers = s }
            in
            case edit of
                Just id ->
                    let
                        ( m3, c3, e3 ) =
                            update shared (OpenEdit id) m2
                    in
                    ( m3, Cmd.batch [ Cmd.map ServersMsg c, c3 ], e3 )

                Nothing ->
                    ( m2, Cmd.map ServersMsg c, [] )

        ServersPoll ->
            update shared (ServersMsg Panels.pollServers) model

        DiscoveryMsg m ->
            let
                ( d, c, added ) =
                    Discovery.update m model.discovery
            in
            ( { model | discovery = d }
            , Cmd.batch
                [ Cmd.map DiscoveryMsg c
                , if added then
                    loadDevices

                  else
                    Cmd.none
                ]
            , []
            )


failText : String -> Http.Error -> String
failText fallback e =
    case e of
        Http.BadBody m ->
            if m == "" then
                fallback

            else
                m

        Http.BadStatus s ->
            "API error: " ++ String.fromInt s

        _ ->
            Api.errorMessage e


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    Sub.batch
        [ Sub.map ActionsMsg (DA.subscriptions model.actions)
        , if model.pendingPreset /= Nothing || model.pendingDelete /= Nothing then
            Ports.confirmAnswer Confirmed

          else
            Sub.none
        , if model.view == List then
            Time.every 30000 (\_ -> ServersPoll)

          else
            Sub.none
        ]



-- VIEW


field : String -> String -> (String -> Msg) -> { placeholder : String, type_ : String, testId : String } -> Html Msg
field labelText val toMsg o =
    label [ class "dm-field", testid (o.testId ++ "-field") ]
        [ span [ class "dm-field-label" ] [ text labelText ]
        , Html.input
            ([ class "dm-input", type_ o.type_, value val, onInput toMsg, testid o.testId ]
                ++ (if o.placeholder == "" then
                        []

                    else
                        [ placeholder o.placeholder ]
                   )
            )
            []
        ]


txt : String -> String -> String -> String -> Model -> Html Msg
txt labelText key ph tid model =
    field labelText (Form.get key model.form) (SetField key) { placeholder = ph, type_ = "text", testId = tid }


numField : String -> String -> String -> String -> Model -> Html Msg
numField labelText key ph tid model =
    field labelText (Form.get key model.form) (SetField key) { placeholder = ph, type_ = "number", testId = tid }


password : String -> String -> String -> String -> Model -> Html Msg
password labelText key ph tid model =
    field labelText (Form.get key model.form) (SetField key) { placeholder = ph, type_ = "password", testId = tid }


onChange : (String -> Msg) -> Html.Attribute Msg
onChange toMsg =
    on "change" (D.map toMsg Html.Events.targetValue)


selectField : String -> String -> (String -> Msg) -> List ( String, String ) -> String -> Html Msg
selectField labelText val toMsg options tid =
    label [ class "dm-field", testid (tid ++ "-field") ]
        [ span [ class "dm-field-label" ] [ text labelText ]
        , select [ class "dm-input", onChange toMsg, testid tid ]
            (List.map (\( v, l ) -> option [ value v, selected (v == val) ] [ text l ]) options)
        ]


hint : List (Html.Attribute Msg) -> List (Html Msg) -> Html Msg
hint attrs =
    p ([ class "dm-hint", style "font-size" "12px", style "color" "var(--text-secondary)", style "margin" "4px 0 0" ] ++ attrs)


section : String -> Html Msg
section s =
    div [ class "dm-section-label" ] [ text s ]


grid : List (Html Msg) -> Html Msg
grid =
    div [ class "dm-form-grid" ]


ifNew : Bool -> String -> String -> String
ifNew isNew a b =
    if isNew then
        a

    else
        b


typeSection : Shared -> Model -> List (Html Msg)
typeSection shared model =
    let
        g k =
            Form.get k model.form

        isNew =
            model.editing == Just New

        t =
            g "type"
    in
    if t == "felicity_inverter" then
        let
            ct =
                g "felicity_connectionType"
        in
        [ section "Modbus Connection"
        , grid
            (selectField "Connection Type"
                ct
                SetConnectionType
                [ ( "fsolar_cloud", "FSolar Cloud API" ), ( "solarman_v5", "Solarman V5 (WiFi Dongle)" ), ( "modbus_tcp", "Modbus TCP" ), ( "modbus_rtu", "Modbus RTU (Serial)" ) ]
                "felicity-connection-type-select"
                :: (if ct /= "fsolar_cloud" then
                        [ numField "Slave ID" "felicity_slaveId" "" "felicity-slave-id-input" model ]

                    else
                        []
                   )
            )
        , if ct == "fsolar_cloud" then
            grid
                [ txt "FSolar Email" "felicity_cloudUserName" "your@email.com" "felicity-cloud-username-input" model
                , password "FSolar Password" "felicity_cloudPassword" (ifNew isNew "Your FSolar password" "unchanged") "felicity-cloud-password-input" model
                , txt "Plant ID" "felicity_cloudStationId" "From FSolar dashboard URL" "felicity-cloud-station-id-input" model
                ]

          else if ct == "solarman_v5" then
            grid
                [ txt "Dongle IP" "felicity_host" "192.168.1.100" "felicity-host-input" model
                , numField "Port" "felicity_port" "" "felicity-port-input" model
                , numField "Logger Serial Number" "felicity_loggerSerial" "From dongle sticker" "felicity-logger-serial-input" model
                ]

          else if ct == "modbus_tcp" then
            grid
                [ txt "Host IP" "felicity_host" "192.168.1.100" "felicity-host-input" model
                , numField "Port" "felicity_port" "" "felicity-port-input" model
                ]

          else
            grid
                [ txt "Serial Port" "felicity_serialPort" "/dev/ttyUSB0" "felicity-serial-port-input" model
                , numField "Baud Rate" "felicity_baudRate" "" "felicity-baud-rate-input" model
                ]
        ]

    else if t == "ecoflow_delta" then
        [ section "EcoFlow API"
        , grid [ txt "Serial Number" "ecoflow_serialNumber" "DAXXXXXXXXXX" "ecoflow-serial-number-input" model ]
        ]

    else if t == "srne_controller" then
        [ section "SRNE Cloud Account"
        , grid
            [ txt "Account email" "srne_username" "you@example.com" "srne-username-input" model
            , password "Password" "srne_password" "" "srne-password-input" model
            , txt "Client ID" "srne_clientId" "WIFI-XXXXXXXX" "srne-client-id-input" model
            ]
        , hint [] [ text "Use your SRNE Monitoring app login. The Client ID is the WIFI-… id shown on the device card in the app." ]
        ]

    else if t == "intelbras_camera" then
        [ section "Intelbras / ONVIF Camera"
        , grid
            [ txt "Camera IP" "onvif_host" "192.168.86.47" "onvif-host-input" model
            , txt "ONVIF port" "onvif_port" "80" "onvif-port-input" model
            , txt "User" "onvif_username" "admin" "onvif-username-input" model
            , password "Password" "onvif_password" (ifNew isNew "Mibo Smart camera password" "unchanged") "onvif-password-input" model
            , selectField "Live stream" (g "onvif_profile") (SetField "onvif_profile") [ ( "sub", "Sub stream (light)" ), ( "main", "Main stream (full resolution)" ) ] "onvif-profile-select"
            ]
        , hint [] [ text "The password is the one set when the camera was registered in Mibo Smart. Live view and snapshots are on the Cameras page." ]
        ]

    else if t == "bambu_printer" then
        [ section "Bambu Lab Printer (LAN)"
        , grid
            [ txt "Printer IP" "bambu_host" "192.168.86.78" "bambu-host-input" model
            , txt "Serial number" "bambu_serial" "22E8AJ640305786" "bambu-serial-input" model
            , password "LAN access code" "bambu_accessCode" (ifNew isNew "8 characters, from the printer screen" "unchanged") "bambu-access-code-input" model
            ]
        , hint [] [ text "On the printer: Settings → Network shows the IP and the access code; Settings → Device shows the serial. Reading status works as-is; pause / stop / light need LAN Only + Developer Mode on the printer." ]
        ]

    else if t == "server" then
        [ section "Server"
        , grid
            [ txt "Host name (as it reports)" "server_host" "mac-server" "server-host-input" model
            , txt "Bridges (IPs / subnets)" "server_bridges" "100.108.160.34, 192.168.86.0/24" "server-bridges-input" model
            ]
        , hint []
            [ text
                ("Devices and services (Ollama, BYD bridge) at these addresses are listed under this server on the Devices page. Reported addresses: "
                    ++ (if g "server_ips" == "" then
                            "—"

                        else
                            g "server_ips"
                       )
                    ++ ". Servers report their battery themselves (Settings → Server Battery); a Mac needs scripts/server-power/install-mac.sh."
                )
            ]
        ]

    else if t == "jbd_bms" then
        [ section (Shared.t shared "devices.jbd.section")
        , grid
            [ txt (Shared.t shared "devices.jbd.address") "jbd_address" "A5:C2:37:18:8F:36" "jbd-address-input" model
            , txt (Shared.t shared "devices.jbd.name") "jbd_name" "DP04S014L4S100A" "jbd-name-input" model
            ]
        , hint [ testid "jbd-hint" ] [ text (Shared.t shared "devices.jbd.hint") ]
        ]

    else if t == "unipower_bms" then
        [ section (Shared.t shared "devices.unipower.section")
        , grid
            [ txt (Shared.t shared "devices.unipower.host") "unipower_host" "100.108.160.34" "unipower-host-input" model
            , txt (Shared.t shared "devices.unipower.port") "unipower_port" "7020" "unipower-port-input" model
            , txt (Shared.t shared "devices.unipower.slave") "unipower_slaveId" "1" "unipower-slave-input" model
            ]
        , hint [ testid "unipower-hint" ] [ text (Shared.t shared "devices.unipower.hint") ]
        ]

    else if t == "battery_bank" then
        [ hint [ testid "battery-bank-hint" ] [ text (Shared.t shared "devices.bank.hint") ] ]

    else if t == "label_printer" then
        [ section "Label printer (Bluetooth)"
        , grid
            [ txt "Bluetooth name" "label_name" "9525#0952525475839" "label-name-input" model
            , txt "Model" "label_model" "WP9525" "label-model-input" model
            , txt "Label width (mm)" "label_widthMm" "14" "label-width-input" model
            , txt "Label length (mm)" "label_heightMm" "40" "label-height-input" model
            , txt "DPI" "label_dpi" "203" "label-dpi-input" model
            ]
        , hint [] [ text "The server never talks to this printer: print from the Labels page in Chrome, Edge, Arc or Android Chrome on https://192.168.1.128:3443. The label size here is the default stock." ]
        ]

    else if String.startsWith "tuya_" t then
        [ section "Tuya Connection"
        , grid
            [ selectField "Connection Mode" (g "tuya_mode") (SetField "tuya_mode") [ ( "tuya_cloud", "Cloud API" ), ( "tuya_local", "Local API" ) ] "tuya-mode-select"
            , txt "Tuya Device ID" "tuya_deviceId" "bfxxxxxxxxxx" "tuya-device-id-input" model
            ]
        ]
            ++ (if g "tuya_switchCode" /= "" then
                    [ hint [ testid "tuya-switch-code" ]
                        [ text "One button of a switch with several ("
                        , Html.code [] [ text (g "tuya_switchCode") ]
                        , text "). Its other buttons are separate devices with the same Tuya Device ID, and they are all read together."
                        ]
                    ]

                else
                    []
               )
            ++ (if g "tuya_mode" == "tuya_local" then
                    [ grid
                        [ txt "Local Key" "tuya_localKey" "" "tuya-local-key-input" model
                        , txt "Device / Bridge IP" "tuya_ip" "192.168.1.50 or bridge tailnet IP" "tuya-ip-input" model
                        , txt "Port" "tuya_port" "6668 (or bridge port)" "tuya-port-input" model
                        , txt "Protocol Version" "tuya_protocolVersion" "3.3" "tuya-protocol-version-input" model
                        ]
                    , hint [] [ text "For a device reached through the Tuya LAN bridge, set the IP to the bridge host (tailnet IP) and the Port to that device's bridge port." ]
                    ]

                else
                    []
               )

    else
        []


toggleRow : String -> Bool -> Msg -> String -> Html Msg
toggleRow labelText on msg tid =
    label [ class "dm-toggle-row", testid (tid ++ "-row") ]
        [ span [ class "dm-field-label" ] [ text labelText ]
        , button
            [ class
                ("toggle "
                    ++ (if on then
                            "on"

                        else
                            ""
                       )
                )
            , onClick msg
            , testid tid
            ]
            []
        ]


roleSection : Model -> List (Html Msg)
roleSection model =
    let
        f =
            model.form

        g k =
            Form.get k f

        presetId =
            g "role_batteryPresetId"
    in
    if not f.roleBattery then
        []

    else
        [ grid
            [ label [ class "dm-field", testid "battery-preset-select-field" ]
                [ span [ class "dm-field-label" ] [ text "Battery Preset" ]
                , select [ class "dm-input", testid "battery-preset-select", onChange PickPreset ]
                    (option [ value "", selected (presetId == "") ] [ text "Custom (manual entry)" ]
                        :: List.map
                            (\( brand, presets ) ->
                                optgroup [ attribute "label" brand ]
                                    (List.map (\p -> option [ value p.id, selected (p.id == presetId) ] [ text p.model ]) presets)
                            )
                            Presets.byBrand
                    )
                ]
            , selectField "Linked Inverter"
                (g "role_linkedInverterId")
                (SetField "role_linkedInverterId")
                (( "", "-- None --" ) :: (model.devices |> List.filter (\d -> d.kind == "felicity_inverter") |> List.map (\d -> ( d.id, d.name ))))
                "battery-linked-inverter-select"
            ]
        , case Presets.find presetId of
            Just p ->
                div [ class "dm-preset-info", testid "battery-preset-info" ]
                    [ text
                        (p.chemistry
                            ++ " "
                            ++ String.fromInt p.cells
                            ++ "S / "
                            ++ String.fromFloat p.nominalVoltage
                            ++ "V / "
                            ++ String.fromFloat p.capacityAh
                            ++ "Ah ("
                            ++ String.fromFloat p.capacityKwh
                            ++ "kWh)"
                        )
                    ]

            Nothing ->
                text ""
        , grid
            [ numField "Capacity (kWh) *" "role_capacityKwh" "e.g. 4.8 (required)" "battery-capacity-kwh-input" model
            , numField "Capacity (Ah)" "role_capacityAh" "e.g. 100" "battery-capacity-ah-input" model
            ]
        , grid
            [ numField "Full Voltage (100% anchor)" "role_socFullVoltage" "53 (default)" "battery-soc-full-voltage-input" model
            , numField "Empty Voltage (0% anchor)" "role_socEmptyVoltage" "47 (default)" "battery-soc-empty-voltage-input" model
            ]
        , div [ style "font-size" "11px", style "color" "var(--text-secondary)", style "margin-top" "-4px", style "margin-bottom" "8px" ]
            [ text "SOC pins to 100% when voltage reaches full threshold at rest, and 0% below empty threshold. Between anchors, energy integration estimates SOC from capacity." ]
        , div [ class "dm-vsoc-map", testid "vsoc-map" ]
            (section "Legacy Voltage → SOC Map (fallback before first calibration)"
                :: List.indexedMap
                    (\i ( v, s ) ->
                        let
                            n =
                                String.fromInt i
                        in
                        div [ class "dm-vsoc-row", testid ("vsoc-row-" ++ n) ]
                            [ Html.input [ class "dm-input dm-vsoc-input", testid ("vsoc-voltage-input-" ++ n), type_ "number", step "0.1", placeholder "Voltage (V)", value v, onInput (VsocVoltage i) ] []
                            , span [ class "dm-vsoc-arrow" ] [ text "→" ]
                            , Html.input [ class "dm-input dm-vsoc-input", testid ("vsoc-soc-input-" ++ n), type_ "number", step "1", placeholder "SOC (%)", value s, onInput (VsocSoc i) ] []
                            , button [ class "dm-btn dm-btn-sm dm-btn-danger", testid ("vsoc-remove-" ++ n), onClick (VsocRemove i) ] [ text "×" ]
                            ]
                    )
                    f.vsoc
                ++ [ button [ class "dm-btn dm-btn-sm", testid "vsoc-add-entry-btn", onClick VsocAdd ] [ text "+ Add Entry" ] ]
            )
        ]


{-| What the device cost and when it was bought, to count it on the Payback page.
-}
paybackSection : Shared -> Model -> List (Html Msg)
paybackSection shared model =
    let
        t k =
            Shared.t shared ("devices.payback." ++ k)

        input_ labelText key kind ph tid =
            field labelText (Form.get key model.form) (SetField key) { placeholder = ph, type_ = kind, testId = tid }
    in
    [ div [ class "dm-section-label", testid "device-payback-section" ] [ text ("💰 " ++ t "section") ]
    , grid
        [ label [ class "dm-field", style "display" "flex", style "flex-direction" "row", style "align-items" "center", style "gap" "8px", style "grid-column" "1 / -1" ]
            [ Html.input [ type_ "checkbox", checked model.form.paybackEnabled, onCheck SetPaybackEnabled, testid "device-payback-enabled" ] []
            , span [ class "dm-field-label", style "margin" "0" ] [ text (t "enabled") ]
            ]
        , input_ (t "price" ++ " (" ++ model.currency ++ ")") "payback_price" "number" "e.g. 8500" "device-payback-price"
        , input_ (t "date") "payback_date" "date" "" "device-payback-date"
        , input_ (t "order") "payback_order" "number" "1" "device-payback-order"
        , hint [ style "margin" "0", style "grid-column" "1 / -1" ] [ text (t "hint") ]
        ]
    ]


formCard : Shared -> Model -> Html Msg
formCard shared model =
    let
        isNew =
            model.editing == Just New

        t =
            Form.get "type" model.form

        canTest =
            not isNew && ((t == "felicity_inverter" && Form.get "felicity_connectionType" model.form == "fsolar_cloud") || t == "intelbras_camera")
    in
    div [ class "dm-form-card", testid "device-form" ]
        ([ div [ class "dm-form-title", testid "device-form-title" ] [ text (ifNew isNew "Add New Device" "Edit Device") ]
         , if model.error /= "" then
            div [ class "dm-error", testid "device-form-error" ] [ text model.error ]

           else
            text ""
         , grid
            [ txt "Device Name" "name" "e.g. Main Inverter" "device-name-input" model
            , selectField "Device Type" t SetType Form.deviceTypes "device-type-select"
            ]
         ]
            ++ typeSection shared model
            ++ [ toggleRow "Enabled" model.form.enabled ToggleEnabled "device-enabled-toggle"
               , toggleRow "Battery Role" model.form.roleBattery ToggleRole "device-battery-role-toggle"
               ]
            ++ roleSection model
            ++ paybackSection shared model
            ++ [ case model.testResult of
                    Just r ->
                        div
                            [ class
                                ("dm-test-result "
                                    ++ (if r.ok then
                                            "dm-test-ok"

                                        else
                                            "dm-test-fail"
                                       )
                                )
                            , testid "device-test-result"
                            , attribute "data-status"
                                (if r.ok then
                                    "ok"

                                 else
                                    "fail"
                                )
                            ]
                            [ text r.message ]

                    Nothing ->
                        text ""
               , div [ class "dm-form-actions" ]
                    (button [ class "dm-btn", onClick Cancel, testid "device-form-cancel-btn" ] [ text "Cancel" ]
                        :: (if canTest then
                                [ button [ class "dm-btn", onClick TestConnection, disabled model.testing, testid "device-form-test-connection-btn" ]
                                    [ text
                                        (if model.testing then
                                            "Testing..."

                                         else
                                            "Test Connection"
                                        )
                                    ]
                                ]

                            else
                                []
                           )
                        ++ [ button [ class "dm-btn dm-btn-primary", onClick Save, disabled model.saving, testid "device-form-save-btn" ]
                                [ text
                                    (if model.saving then
                                        "Saving..."

                                     else
                                        ifNew isNew "Create Device" "Save Changes"
                                    )
                                ]
                           ]
                    )
               ]
        )


deviceRow : Shared -> Model -> Device -> Html Msg
deviceRow shared model d =
    let
        live =
            Dict.get d.id shared.readings

        liveStatus =
            live |> Maybe.map (\r -> (DA.deviceStatus d.kind r shared.now Nothing).text)

        lastSeen =
            d.lastSeen
                |> Maybe.andThen
                    (\x ->
                        if x == 0 then
                            Nothing

                        else
                            Just x
                    )

        recent =
            case lastSeen of
                Just ls ->
                    shared.now - ls < 120000

                Nothing ->
                    False
    in
    div
        [ class "dm-device-row"
        , testid "device-row"
        , attribute "data-device-id" d.id
        , attribute "data-device-name" d.name
        , attribute "data-device-type" d.kind
        ]
        [ div [ class "dm-device-row-status" ]
            [ div
                [ class "status-dot"
                , style "background"
                    (if recent then
                        "var(--accent-battery)"

                     else
                        "var(--border)"
                    )
                ]
                []
            ]
        , div [ class "dm-device-row-info" ]
            [ span [ class "dm-device-row-name", testid "device-row-name" ]
                [ span [ style "margin-right" "6px" ] [ text (DA.deviceIcon d.name d.kind) ], text d.name ]
            , span [ class "dm-device-row-meta" ]
                ([ text
                    (Form.deviceTypeLabel d.kind
                        ++ " / "
                        ++ (if d.enabled then
                                "Enabled"

                            else
                                "Disabled"
                           )
                    )
                 ]
                    ++ (case liveStatus of
                            Just s ->
                                [ span [ testid "device-row-status" ] [ text (" / " ++ s) ] ]

                            Nothing ->
                                []
                       )
                    ++ [ text (" / Last seen: " ++ TimeFmt.timeAgo shared.zone shared.now lastSeen) ]
                    ++ (case Dict.get d.id model.payback of
                            Just pb ->
                                [ text " "
                                , a [ href "/payback", class "dm-payback-badge", testid "device-row-payback" ]
                                    [ text
                                        (if pb.paid then
                                            Shared.t shared "devices.payback.badgePaid"

                                         else
                                            Shared.tv shared "devices.payback.badgePct" [ ( "pct", String.fromInt (round pb.pct) ) ]
                                        )
                                    ]
                                ]

                            Nothing ->
                                []
                       )
                )
            ]
        , div [ class "dm-device-row-actions" ]
            ([ Html.map ActionsMsg (DA.switch identity model.actions d (Maybe.withDefault Dict.empty live))
             , button [ class "dm-btn dm-btn-sm", onClick (OpenActions d.id), testid "device-row-actions-btn" ] [ text "Actions" ]
             ]
                ++ (case Dict.get d.id model.library of
                        Just item ->
                            [ a [ class "dm-btn dm-btn-sm", href ("/library?item=" ++ item), style "text-decoration" "none", testid "device-row-manuals" ] [ text "📚 Manuals" ] ]

                        Nothing ->
                            []
                   )
                ++ [ button [ class "dm-btn dm-btn-sm", onClick (OpenEdit d.id), testid "device-row-edit-btn" ] [ text "Edit" ]
                   , button [ class "dm-btn dm-btn-sm dm-btn-danger", onClick (Delete d.id), testid "device-row-delete-btn" ] [ text "Delete" ]
                   ]
            )
        ]


view : Shared -> Model -> Html Msg
view shared model =
    div [ class "dm-container", testid "device-manager" ]
        (List.concat
            [ [ div [ class "dm-header" ]
                    [ span [ class "card-title" ] [ text ("Devices (" ++ String.fromInt (List.length model.devices) ++ ")") ]
                    , if model.view == List then
                        div [ style "display" "flex", style "gap" "8px" ]
                            ([ button [ class "dm-btn", onClick ShowDiscover, testid "device-discover-btn" ] [ text "Discover Devices" ]
                             , button
                                [ class
                                    ("dm-btn "
                                        ++ (if model.wizardAvailable then
                                                ""

                                            else
                                                "dm-btn-primary"
                                           )
                                    )
                                , onClick OpenNew
                                , testid "device-add-manually-btn"
                                ]
                                [ text "+ Add Manually" ]
                             ]
                                ++ (if model.wizardAvailable then
                                        [ button [ class "dm-btn dm-btn-primary", onClick GoWizard, testid "device-add-btn" ] [ text ("+ " ++ Shared.t shared "onboarding.addDevice") ] ]

                                    else
                                        []
                                   )
                            )

                      else
                        button [ class "dm-btn", onClick Cancel, testid "device-back-to-list-btn" ] [ text "Back to List" ]
                    ]
              ]
            , if model.view == List then
                [ Html.map ServersMsg (Panels.viewServers shared model.servers)
                , Html.map BridgeMsg (Panels.viewBridge shared model.bridge)
                ]

              else
                []
            , if model.view == Discover then
                List.map (Html.map DiscoveryMsg) (Discovery.view model.discovery)

              else
                []
            , if model.view == FormView then
                [ formCard shared model ]

              else
                []
            , if List.isEmpty model.devices && model.view == List then
                [ div [ class "dm-empty" ]
                    [ p [] [ text "No devices configured yet." ]
                    , p [] [ text "Click ", strong [] [ text "Discover Devices" ], text " to find your Tuya devices, or ", strong [] [ text "+ Add Manually" ], text " to enter device details." ]
                    ]
                ]

              else
                []
            , if (model.view == List || model.view == Discover) && not (List.isEmpty model.devices) then
                (if model.view == Discover then
                    [ div [ style "margin-top" "20px", style "margin-bottom" "4px", class "card-title" ] [ text "Registered Devices" ] ]

                 else
                    []
                )
                    ++ [ div
                            ([ class "dm-device-list", testid "device-list" ]
                                ++ (if model.view == Discover then
                                        [ style "margin-top" "8px" ]

                                    else
                                        []
                                   )
                            )
                            (List.map (deviceRow shared model) model.devices)
                       ]

              else
                []
            , [ Html.map ActionsMsg (DA.dialog identity shared model.actions model.devices shared.readings) ]
            ]
        )
