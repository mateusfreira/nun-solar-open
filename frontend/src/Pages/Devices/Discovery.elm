module Pages.Devices.Discovery exposing (Model, Msg, TuyaFound, init, tuyaAddBody, tuyaDecoder, tuyaKey, tuyaMeta, update, view)

{-| "Discover Devices": local Tuya LAN scan, EcoFlow and Tuya cloud discovery
(React DeviceManager TuyaLocalDiscovery / EcoFlowDiscovery / TuyaDiscovery).
`update` says when a device was added, so the page reloads its list.

A Tuya switch with several buttons is listed once per button: each button is
added as a device of its own (`switchCode` says which relay it is).

-}

import Api
import Html exposing (Html, button, div, p, span, strong, text)
import Html.Attributes exposing (attribute, class, disabled, style, title)
import Html.Events exposing (onClick)
import Http
import Json.Decode as D
import Json.Encode as E
import Ui.DeviceActions as DA


{-| One row of the Tuya list. `switchCode`, `button` and `buttons` are set for
one button of a switch with several ("" and 0 otherwise). `viaGateway`: Zigbee
or Bluetooth, behind a gateway, with no address of its own.
-}
type alias TuyaFound =
    { id : String
    , name : String
    , category : String
    , categoryName : String
    , productName : String
    , online : Bool
    , ip : String
    , localKey : String
    , suggestedType : String
    , alreadyAdded : Bool
    , switchCode : String
    , button : Int
    , buttons : Int
    , viaGateway : Bool
    }


{-| The buttons of one switch share its Tuya id: a row is its id and its button.
-}
tuyaKey : TuyaFound -> String
tuyaKey d =
    d.id ++ "#" ++ d.switchCode


type alias LocalFound =
    { id : String, ip : String, version : String, name : String, localKey : String, alreadyAdded : Bool, connectionMode : Maybe String }


type alias EcoFound =
    { serial : String, name : String, productName : String, online : Bool, alreadyAdded : Bool }


type alias Panel a =
    { items : List a, loading : Bool, error : String, busy : Maybe String }


emptyPanel : Panel a
emptyPanel =
    { items = [], loading = False, error = "", busy = Nothing }


type alias Model =
    { tuya : Panel TuyaFound, local : Panel LocalFound, eco : Panel EcoFound }


init : Model
init =
    { tuya = emptyPanel, local = emptyPanel, eco = emptyPanel }


type Msg
    = ScanTuya
    | TuyaScanned (Result Http.Error (List TuyaFound))
    | AddTuya (List TuyaFound)
    | TuyaAdded (List TuyaFound) (Result Http.Error ())
    | ScanLocal
    | LocalScanned (Result Http.Error (List LocalFound))
    | UpdateLocal (List ( LocalFound, Bool ))
    | LocalUpdated (List ( LocalFound, Bool )) (Result Http.Error ())
    | ScanEco
    | EcoScanned (Result Http.Error (List EcoFound))
    | AddEco (List EcoFound)
    | EcoAdded (List EcoFound) (Result Http.Error ())


str : String -> D.Decoder String
str k =
    D.oneOf [ D.field k (D.nullable D.string) |> D.map (Maybe.withDefault ""), D.succeed "" ]


bool : String -> D.Decoder Bool
bool k =
    D.oneOf [ D.field k D.bool, D.succeed False ]


int : String -> D.Decoder Int
int k =
    D.oneOf [ D.field k D.int, D.succeed 0 ]


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


tuyaDecoder : D.Decoder TuyaFound
tuyaDecoder =
    D.succeed TuyaFound
        |> andMap (str "tuyaDeviceId")
        |> andMap (str "name")
        |> andMap (str "category")
        |> andMap (str "categoryName")
        |> andMap (str "productName")
        |> andMap (bool "online")
        |> andMap (str "ip")
        |> andMap (str "localKey")
        |> andMap (str "suggestedType")
        |> andMap (bool "alreadyAdded")
        |> andMap (str "switchCode")
        |> andMap (int "button")
        |> andMap (int "buttons")
        |> andMap (bool "viaGateway")


{-| What "+ Add" sends: the button too, when the row is one of several.
-}
tuyaAddBody : TuyaFound -> E.Value
tuyaAddBody d =
    E.object
        ([ ( "tuyaDeviceId", E.string d.id ), ( "name", E.string d.name ), ( "type", E.string d.suggestedType ) ]
            ++ optional "localKey" d.localKey
            ++ optional "ip" d.ip
            ++ optional "category" d.category
            ++ optional "switchCode" d.switchCode
        )


{-| The line under the name: product, which button, id, how it is reached.
-}
tuyaMeta : TuyaFound -> String
tuyaMeta d =
    let
        when cond s =
            if cond then
                s

            else
                ""
    in
    (if d.productName /= "" then
        d.productName

     else
        d.categoryName
    )
        ++ when (d.button > 0) (" · Button " ++ String.fromInt d.button ++ " of " ++ String.fromInt d.buttons)
        ++ " · ID: "
        ++ d.id
        ++ when (d.ip /= "") (" / IP: " ++ d.ip)
        ++ when d.viaGateway " / Zigbee, read through the Tuya cloud"
        ++ when (d.localKey /= "") " / Key: fetched"
        ++ when (not d.online) " (offline)"


localDecoder : D.Decoder LocalFound
localDecoder =
    D.succeed LocalFound
        |> andMap (str "tuyaDeviceId")
        |> andMap (str "ip")
        |> andMap (str "version")
        |> andMap (str "name")
        |> andMap (str "localKey")
        |> andMap (bool "alreadyAdded")
        |> andMap (D.oneOf [ D.field "connectionMode" (D.nullable D.string), D.succeed Nothing ])


ecoDecoder : D.Decoder EcoFound
ecoDecoder =
    D.succeed EcoFound
        |> andMap (str "serialNumber")
        |> andMap (str "name")
        |> andMap (str "productName")
        |> andMap (bool "online")
        |> andMap (bool "alreadyAdded")


errText : String -> Http.Error -> String
errText fallback e =
    case e of
        Http.BadBody m ->
            if m == "" then
                fallback

            else
                m

        _ ->
            Api.errorMessage e


optional : String -> String -> List ( String, E.Value )
optional k v =
    if v == "" then
        []

    else
        [ ( k, E.string v ) ]


{-| The model, commands, and whether the page should reload its device list.
-}
update : Msg -> Model -> ( Model, Cmd Msg, Bool )
update msg model =
    let
        tuya =
            model.tuya

        local =
            model.local

        eco =
            model.eco
    in
    case msg of
        ScanTuya ->
            ( { model | tuya = { tuya | loading = True, error = "" } }, Api.getJson "/api/discovery/tuya" (D.list tuyaDecoder) TuyaScanned, False )

        TuyaScanned (Ok items) ->
            ( { model | tuya = { tuya | loading = False, items = items } }, Cmd.none, False )

        TuyaScanned (Err e) ->
            ( { model | tuya = { tuya | loading = False, error = errText "Discovery failed" e } }, Cmd.none, False )

        AddTuya [] ->
            ( model, Cmd.none, False )

        AddTuya ((d :: _) as queue) ->
            ( { model | tuya = { tuya | busy = Just (tuyaKey d) } }
            , Api.sendJson "POST"
                "/api/discovery/tuya/add"
                (tuyaAddBody d)
                (D.succeed ())
                (TuyaAdded queue)
            , False
            )

        TuyaAdded queue result ->
            case ( queue, result ) of
                ( d :: rest, Ok () ) ->
                    let
                        ( m2, c, _ ) =
                            update (AddTuya rest)
                                { model
                                    | tuya =
                                        { tuya
                                            | busy = Nothing
                                            , items =
                                                List.map
                                                    (\i ->
                                                        if tuyaKey i == tuyaKey d then
                                                            { i | alreadyAdded = True }

                                                        else
                                                            i
                                                    )
                                                    tuya.items
                                        }
                                }
                    in
                    ( m2, c, True )

                ( _ :: rest, Err e ) ->
                    let
                        ( m2, c, _ ) =
                            update (AddTuya rest) { model | tuya = { tuya | busy = Nothing, error = errText "Failed to add device" e } }
                    in
                    ( m2, c, False )

                _ ->
                    ( model, Cmd.none, False )

        ScanLocal ->
            ( { model | local = { local | loading = True, error = "" } }, Api.getJson "/api/discovery/tuya/local" (D.list localDecoder) LocalScanned, False )

        LocalScanned (Ok items) ->
            ( { model | local = { local | loading = False, items = items } }, Cmd.none, False )

        LocalScanned (Err e) ->
            ( { model | local = { local | loading = False, error = errText "Local scan failed" e } }, Cmd.none, False )

        UpdateLocal [] ->
            ( model, Cmd.none, False )

        UpdateLocal ((( d, toLocal ) :: _) as queue) ->
            ( { model | local = { local | busy = Just d.id } }
            , Api.sendJson "POST"
                "/api/discovery/tuya/local/update-ip"
                (E.object [ ( "tuyaDeviceId", E.string d.id ), ( "ip", E.string d.ip ), ( "version", E.string d.version ), ( "switchToLocal", E.bool toLocal ) ])
                (D.succeed ())
                (LocalUpdated queue)
            , False
            )

        LocalUpdated queue result ->
            case ( queue, result ) of
                ( ( d, toLocal ) :: rest, Ok () ) ->
                    let
                        ( m2, c, _ ) =
                            update (UpdateLocal rest)
                                { model
                                    | local =
                                        { local
                                            | busy = Nothing
                                            , items =
                                                List.map
                                                    (\i ->
                                                        if i.id == d.id && toLocal then
                                                            { i | connectionMode = Just "tuya_local" }

                                                        else
                                                            i
                                                    )
                                                    local.items
                                        }
                                }
                    in
                    ( m2, c, True )

                ( _ :: rest, Err e ) ->
                    let
                        ( m2, c, _ ) =
                            update (UpdateLocal rest) { model | local = { local | busy = Nothing, error = errText "Failed to update device" e } }
                    in
                    ( m2, c, False )

                _ ->
                    ( model, Cmd.none, False )

        ScanEco ->
            ( { model | eco = { eco | loading = True, error = "" } }, Api.getJson "/api/discovery/ecoflow" (D.list ecoDecoder) EcoScanned, False )

        EcoScanned (Ok items) ->
            ( { model | eco = { eco | loading = False, items = items } }, Cmd.none, False )

        EcoScanned (Err e) ->
            ( { model | eco = { eco | loading = False, error = errText "Discovery failed" e } }, Cmd.none, False )

        AddEco [] ->
            ( model, Cmd.none, False )

        AddEco ((d :: _) as queue) ->
            ( { model | eco = { eco | busy = Just d.serial } }
            , Api.sendJson "POST" "/api/discovery/ecoflow/add" (E.object [ ( "serialNumber", E.string d.serial ), ( "name", E.string d.name ) ]) (D.succeed ()) (EcoAdded queue)
            , False
            )

        EcoAdded queue result ->
            case ( queue, result ) of
                ( d :: rest, Ok () ) ->
                    let
                        ( m2, c, _ ) =
                            update (AddEco rest)
                                { model
                                    | eco =
                                        { eco
                                            | busy = Nothing
                                            , items =
                                                List.map
                                                    (\i ->
                                                        if i.serial == d.serial then
                                                            { i | alreadyAdded = True }

                                                        else
                                                            i
                                                    )
                                                    eco.items
                                        }
                                }
                    in
                    ( m2, c, True )

                ( _ :: rest, Err e ) ->
                    let
                        ( m2, c, _ ) =
                            update (AddEco rest) { model | eco = { eco | busy = Nothing, error = errText "Failed to add device" e } }
                    in
                    ( m2, c, False )

                _ ->
                    ( model, Cmd.none, False )


dot : Bool -> Html msg
dot online =
    div [ class "dm-discovered-status" ]
        [ div
            [ class "status-dot"
            , style "width" "8px"
            , style "height" "8px"
            , style "background"
                (if online then
                    "var(--accent-battery)"

                 else
                    "var(--border)"
                )
            ]
            []
        ]


header : String -> List (Html Msg) -> Html Msg
header title_ buttons =
    div [ class "dm-discovery-header" ]
        [ span [ class "dm-discovery-title" ] [ text title_ ]
        , div [ style "display" "flex", style "gap" "8px" ] buttons
        ]


errorLine : String -> Html msg
errorLine e =
    if e == "" then
        text ""

    else
        div [ class "dm-error" ] [ text e ]


view : Model -> List (Html Msg)
view model =
    [ viewLocal model.local
    , viewEco model.eco
    , viewTuya model.tuya
    ]


viewTuya : Panel TuyaFound -> Html Msg
viewTuya st =
    let
        pending =
            List.filter (not << .alreadyAdded) st.items
    in
    div [ class "dm-discovery" ]
        [ header "Discover Tuya Devices"
            ((if not (List.isEmpty st.items) && not (List.isEmpty pending) then
                [ button [ class "dm-btn dm-btn-sm dm-btn-primary", onClick (AddTuya pending) ] [ text "Add All" ] ]

              else
                []
             )
                ++ [ button [ class "dm-btn dm-btn-sm", onClick ScanTuya, disabled st.loading ]
                        [ text
                            (if st.loading then
                                "Scanning..."

                             else if List.isEmpty st.items then
                                "Scan"

                             else
                                "Refresh"
                            )
                        ]
                   ]
            )
        , errorLine st.error
        , if not st.loading && List.isEmpty st.items && st.error == "" then
            p [ class "dm-discovery-hint" ] [ text "Click ", strong [] [ text "Scan" ], text " to discover devices linked to your Tuya account." ]

          else
            text ""
        , if List.isEmpty st.items then
            text ""

          else
            div [ class "dm-discovered-list" ]
                (List.map
                    (\d ->
                        div [ class "dm-discovered-item", attribute "data-testid" "tuya-discovered", attribute "data-tuya-id" d.id, attribute "data-switch-code" d.switchCode ]
                            [ dot d.online
                            , div [ class "dm-discovered-info" ]
                                [ span [ class "dm-discovered-name" ] [ span [ style "margin-right" "6px" ] [ text (DA.deviceIcon d.name d.suggestedType) ], text d.name ]
                                , span [ class "dm-discovered-meta" ] [ text (tuyaMeta d) ]
                                ]
                            , div [ class "dm-discovered-action" ]
                                [ if d.alreadyAdded then
                                    span [ class "dm-discovered-added", attribute "data-testid" "tuya-discovered-added" ] [ text "Added" ]

                                  else
                                    button [ class "dm-btn dm-btn-sm dm-btn-primary", onClick (AddTuya [ d ]), disabled (st.busy == Just (tuyaKey d)), attribute "data-testid" "tuya-discovered-add" ]
                                        [ text
                                            (if st.busy == Just (tuyaKey d) then
                                                "Adding..."

                                             else
                                                "+ Add"
                                            )
                                        ]
                                ]
                            ]
                    )
                    st.items
                )
        ]


viewLocal : Panel LocalFound -> Html Msg
viewLocal st =
    let
        eligible =
            List.filter (\d -> d.alreadyAdded && d.localKey /= "" && d.connectionMode /= Just "tuya_local") st.items
    in
    div [ class "dm-discovery" ]
        [ header "Local Network Scan (no cloud needed)"
            ((if List.isEmpty eligible then
                []

              else
                [ button [ class "dm-btn dm-btn-sm dm-btn-primary", onClick (UpdateLocal (List.map (\d -> ( d, True )) eligible)) ] [ text "Switch All to Local" ] ]
             )
                ++ [ button [ class "dm-btn dm-btn-sm", onClick ScanLocal, disabled st.loading ]
                        [ text
                            (if st.loading then
                                "Scanning LAN..."

                             else if List.isEmpty st.items then
                                "Scan LAN"

                             else
                                "Rescan"
                            )
                        ]
                   ]
            )
        , errorLine st.error
        , if not st.loading && List.isEmpty st.items && st.error == "" then
            p [ class "dm-discovery-hint" ] [ text "Listens for Tuya device UDP broadcasts on the local network. No cloud API calls needed." ]

          else
            text ""
        , if st.loading && List.isEmpty st.items then
            p [ class "dm-discovery-hint" ] [ text "Listening for device broadcasts (~8 seconds)..." ]

          else
            text ""
        , if List.isEmpty st.items then
            text ""

          else
            div [ class "dm-discovered-list" ]
                (List.map
                    (\d ->
                        let
                            isLocal =
                                d.connectionMode == Just "tuya_local"

                            canSwitch =
                                d.alreadyAdded && d.localKey /= "" && not isLocal

                            busy =
                                st.busy == Just d.id

                            dots =
                                if busy then
                                    "..."

                                else
                                    ""
                        in
                        div [ class "dm-discovered-item" ]
                            [ dot True
                            , div [ class "dm-discovered-info" ]
                                [ span [ class "dm-discovered-name" ]
                                    [ text
                                        (if d.name /= "" then
                                            d.name

                                         else
                                            "Device " ++ String.right 6 d.id
                                        )
                                    ]
                                , span [ class "dm-discovered-meta" ]
                                    [ text
                                        ("IP: "
                                            ++ d.ip
                                            ++ " · v"
                                            ++ d.version
                                            ++ " · ID: "
                                            ++ d.id
                                            ++ (if d.localKey /= "" then
                                                    " / Key: " ++ d.localKey

                                                else
                                                    " / No key"
                                               )
                                            ++ (if d.alreadyAdded then
                                                    if isLocal then
                                                        " / LOCAL"

                                                    else
                                                        " / CLOUD"

                                                else
                                                    ""
                                               )
                                        )
                                    ]
                                ]
                            , div [ class "dm-discovered-action", style "display" "flex", style "gap" "6px" ]
                                (if d.alreadyAdded then
                                    [ button [ class "dm-btn dm-btn-sm", onClick (UpdateLocal [ ( d, False ) ]), disabled busy, title "Update IP and protocol version" ]
                                        [ text
                                            (if busy then
                                                dots

                                             else
                                                "Update IP"
                                            )
                                        ]
                                    ]
                                        ++ (if canSwitch then
                                                [ button [ class "dm-btn dm-btn-sm dm-btn-primary", onClick (UpdateLocal [ ( d, True ) ]), disabled busy, title "Switch to local LAN control (no cloud API calls)" ]
                                                    [ text
                                                        (if busy then
                                                            dots

                                                         else
                                                            "Go Local"
                                                        )
                                                    ]
                                                ]

                                            else
                                                []
                                           )
                                        ++ (if isLocal then
                                                [ span [ class "dm-discovered-added" ] [ text "Local" ] ]

                                            else
                                                []
                                           )

                                 else
                                    [ span [ class "dm-discovered-meta" ] [ text "Not registered" ] ]
                                )
                            ]
                    )
                    st.items
                )
        ]


viewEco : Panel EcoFound -> Html Msg
viewEco st =
    let
        pending =
            List.filter (not << .alreadyAdded) st.items
    in
    div [ class "dm-discovery" ]
        [ header "Discover EcoFlow Devices"
            ((if not (List.isEmpty st.items) && not (List.isEmpty pending) then
                [ button [ class "dm-btn dm-btn-sm dm-btn-primary", onClick (AddEco pending) ] [ text "Add All" ] ]

              else
                []
             )
                ++ [ button [ class "dm-btn dm-btn-sm", onClick ScanEco, disabled st.loading ]
                        [ text
                            (if st.loading then
                                "Scanning..."

                             else if List.isEmpty st.items then
                                "Scan"

                             else
                                "Refresh"
                            )
                        ]
                   ]
            )
        , errorLine st.error
        , if not st.loading && List.isEmpty st.items && st.error == "" then
            p [ class "dm-discovery-hint" ] [ text "Click ", strong [] [ text "Scan" ], text " to discover EcoFlow devices linked to your developer account." ]

          else
            text ""
        , if List.isEmpty st.items then
            text ""

          else
            div [ class "dm-discovered-list" ]
                (List.map
                    (\d ->
                        div [ class "dm-discovered-item" ]
                            [ dot d.online
                            , div [ class "dm-discovered-info" ]
                                [ span [ class "dm-discovered-name" ] [ span [ style "margin-right" "6px" ] [ text (DA.deviceIcon d.name "ecoflow_delta") ], text d.name ]
                                , span [ class "dm-discovered-meta" ]
                                    [ text
                                        (d.productName
                                            ++ " · SN: "
                                            ++ d.serial
                                            ++ (if d.online then
                                                    ""

                                                else
                                                    " (offline)"
                                               )
                                        )
                                    ]
                                ]
                            , div [ class "dm-discovered-action" ]
                                [ if d.alreadyAdded then
                                    span [ class "dm-discovered-added" ] [ text "Added" ]

                                  else
                                    button [ class "dm-btn dm-btn-sm dm-btn-primary", onClick (AddEco [ d ]), disabled (st.busy == Just d.serial) ]
                                        [ text
                                            (if st.busy == Just d.serial then
                                                "Adding..."

                                             else
                                                "+ Add"
                                            )
                                        ]
                                ]
                            ]
                    )
                    st.items
                )
        ]
