module Pages.Devices.Panels exposing
    ( Bridge
    , BridgeMsg
    , BridgeState
    , ServersMsg
    , ServersState
    , Usage
    , bridgeDecoder
    , initBridge
    , initServers
    , pollServers
    , isoToMillis
    , updateBridge
    , updateServers
    , usageNote
    , viewBridge
    , viewServers
    )

{-| The read-only panels above the device list: the Tuya LAN bridge
(React TuyaBridgePanel) and the homelab servers (React ServersPanel).
-}

import Api
import Html exposing (Html, button, div, p, span, strong, table, tbody, td, text, th, thead, tr)
import Html.Attributes exposing (attribute, class, style, title)
import Html.Events exposing (onClick)
import Http
import Json.Decode as D
import Set exposing (Set)
import Shared exposing (Shared, testid)
import TimeFmt
import Ui.DeviceActions as DA



-- Tuya LAN bridge


type alias BridgeDevice =
    { id : String
    , name : String
    , ip : String
    , port_ : Int
    , protocolVersion : String
    , lastSeen : Maybe Int
    , reachable : Bool
    }


{-| Today's Tuya cloud calls against the daily budget. `pausedUntil`: every
call is refused until then. `readsPausedUntil`: only readings are refused, the
calls left are kept for switch commands.
-}
type alias Usage =
    { calls : Int, budget : Int, pausedUntil : Maybe String, readsPausedUntil : Maybe String }


{-| What the usage line says after the count. `clock` turns the server's ISO
time into the local HH:MM.
-}
usageNote : (String -> String) -> Usage -> String
usageNote clock u =
    case ( u.pausedUntil, u.readsPausedUntil ) of
        ( Just until, _ ) ->
            " — budget spent, cloud calls paused until " ++ clock until

        ( Nothing, Just until ) ->
            " — readings paused until " ++ clock until ++ ", the last " ++ String.fromInt (u.budget - u.calls) ++ " calls are kept for switch commands"

        ( Nothing, Nothing ) ->
            " — the server stops calling the cloud at the budget until midnight UTC"


type alias Bridge =
    { hosts : List String
    , devices : List BridgeDevice
    , cloud : List String
    , cloudUsage : Maybe Usage
    }


type alias BridgeState =
    { data : Maybe Bridge, error : Maybe String, loading : Bool }


type BridgeMsg
    = BridgeLoaded (Result Http.Error Bridge)
    | BridgeRefresh


bridgeDecoder : D.Decoder Bridge
bridgeDecoder =
    D.map4 Bridge
        (D.oneOf [ D.field "hosts" (D.list (D.field "host" D.string)), D.succeed [] ])
        (D.oneOf
            [ D.field "devices"
                (D.list
                    (D.map7 BridgeDevice
                        (D.field "id" D.string)
                        (D.field "name" D.string)
                        (D.oneOf [ D.field "ip" D.string, D.succeed "" ])
                        (D.oneOf [ D.field "port" D.int, D.succeed 6668 ])
                        (D.oneOf [ D.field "protocolVersion" D.string, D.succeed "3.3" ])
                        (D.maybe (D.field "lastSeen" D.int))
                        (D.oneOf [ D.field "reachable" D.bool, D.succeed False ])
                    )
                )
            , D.succeed []
            ]
        )
        (D.oneOf [ D.field "cloud" (D.list (D.field "name" D.string)), D.succeed [] ])
        (D.maybe
            (D.field "cloudUsage"
                (D.map4 Usage
                    (D.field "calls" D.int)
                    (D.field "budget" D.int)
                    (D.oneOf [ D.field "pausedUntil" (D.nullable D.string), D.succeed Nothing ])
                    (D.oneOf [ D.field "readsPausedUntil" (D.nullable D.string), D.succeed Nothing ])
                )
            )
        )


initBridge : ( BridgeState, Cmd BridgeMsg )
initBridge =
    ( { data = Nothing, error = Nothing, loading = True }, Api.getJson "/api/tuya-bridge" bridgeDecoder BridgeLoaded )


updateBridge : BridgeMsg -> BridgeState -> ( BridgeState, Cmd BridgeMsg )
updateBridge msg st =
    case msg of
        BridgeLoaded (Ok d) ->
            ( { st | data = Just d, error = Nothing, loading = False }, Cmd.none )

        BridgeLoaded (Err e) ->
            ( { st | error = Just (Api.errorMessage e), loading = False }, Cmd.none )

        BridgeRefresh ->
            ( { st | loading = True }, Api.getJson "/api/tuya-bridge" bridgeDecoder BridgeLoaded )


bridgeAgo : Int -> Maybe Int -> String
bridgeAgo now ts =
    case ts of
        Nothing ->
            "never"

        Just t ->
            if t == 0 then
                "never"

            else
                let
                    diff =
                        now - t
                in
                if diff < 60000 then
                    "just now"

                else if diff < 3600000 then
                    String.fromInt (diff // 60000) ++ "m ago"

                else if diff < 86400000 then
                    String.fromInt (diff // 3600000) ++ "h ago"

                else
                    String.fromInt (diff // 86400000) ++ "d ago"


secondary : String
secondary =
    "var(--text-secondary)"


borderLine : String
borderLine =
    "1px solid var(--border-color, rgba(128,128,128,0.25))"


panelStyle : List (Html.Attribute msg)
panelStyle =
    [ style "border" borderLine
    , style "border-radius" "10px"
    , style "padding" "14px 16px"
    , style "margin-bottom" "16px"
    , style "background" "var(--card-bg, rgba(128,128,128,0.06))"
    ]


cell : String -> List (Html msg) -> Html msg
cell pad =
    td [ style "padding" pad ]


{-| Days since 1970-01-01 for a civil date (Howard Hinnant's algorithm).
-}
daysFromCivil : Int -> Int -> Int -> Int
daysFromCivil y0 m d =
    let
        y =
            if m <= 2 then
                y0 - 1

            else
                y0

        era =
            (if y >= 0 then
                y

             else
                y - 399
            )
                // 400

        yoe =
            y - era * 400

        mp =
            if m > 2 then
                m - 3

            else
                m + 9

        doy =
            (153 * mp + 2) // 5 + d - 1

        doe =
            yoe * 365 + yoe // 4 - yoe // 100 + doy
    in
    era * 146097 + doe - 719468


{-| "2026-11-04T00:00:00.000Z" → milliseconds (UTC only, which is what the server sends).
-}
isoToMillis : String -> Maybe Int
isoToMillis s =
    let
        n a b =
            String.slice a b s |> String.toInt
    in
    case [ n 0 4, n 5 7, n 8 10, n 11 13, n 14 16, n 17 19 ] of
        [ Just y, Just mo, Just d, Just h, Just mi, Just se ] ->
            Just ((daysFromCivil y mo d * 86400 + h * 3600 + mi * 60 + se) * 1000)

        [ Just y, Just mo, Just d, _, _, _ ] ->
            Just (daysFromCivil y mo d * 86400000)

        _ ->
            Nothing


viewBridge : Shared -> BridgeState -> Html BridgeMsg
viewBridge shared st =
    let
        hidden =
            case st.data of
                Just d ->
                    not st.loading && st.error == Nothing && List.isEmpty d.devices && d.cloudUsage == Nothing

                Nothing ->
                    False
    in
    if hidden then
        text ""

    else
        div (testid "tuya-bridge-panel" :: panelStyle)
            (List.concat
                [ [ div [ class "tbp-head", style "display" "flex", style "align-items" "center", style "justify-content" "space-between", style "gap" "12px" ]
                        [ div [ class "tbp-title", style "display" "flex", style "align-items" "center", style "gap" "8px" ]
                            ([ span [ style "font-size" "16px" ] [ text "🔌" ]
                             , strong [] [ text "Tuya LAN bridge" ]
                             ]
                                ++ (case st.data of
                                        Just d ->
                                            if List.isEmpty d.hosts then
                                                []

                                            else
                                                [ span [ class "tbp-host", testid "tuya-bridge-host", style "font-size" "12px", style "color" secondary ] [ text ("host " ++ String.join ", " d.hosts) ] ]

                                        Nothing ->
                                            []
                                   )
                            )
                        , button [ testid "tuya-bridge-refresh", onClick BridgeRefresh, class "dm-btn", style "font-size" "12px", style "padding" "4px 10px", style "cursor" "pointer" ]
                            [ text
                                (if st.loading then
                                    "Checking…"

                                 else
                                    "Refresh"
                                )
                            ]
                        ]
                  , p [ style "font-size" "12px", style "color" secondary, style "margin" "6px 0 10px" ]
                        [ text "These Tuya devices are polled and controlled locally through the bridge — no Tuya cloud calls." ]
                  ]
                , case st.error of
                    Just e ->
                        [ div [ testid "tuya-bridge-error", style "color" "var(--danger, #d33)", style "font-size" "13px" ] [ text e ] ]

                    Nothing ->
                        []
                , case st.data of
                    Just d ->
                        bridgeBody shared d

                    Nothing ->
                        []
                ]
            )


bridgeBody : Shared -> Bridge -> List (Html BridgeMsg)
bridgeBody shared d =
    let
        pad =
            "6px 8px"

        usageView u =
            let
                pct =
                    if u.budget == 0 then
                        0

                    else
                        DA.jsRound (toFloat u.calls / toFloat u.budget * 100)

                -- Readings stop before the budget is spent: the calls left are kept for switch commands.
                readsPaused =
                    u.pausedUntil == Nothing && u.readsPausedUntil /= Nothing

                color =
                    if u.pausedUntil /= Nothing then
                        "var(--danger, #d33)"

                    else if readsPaused || pct >= 80 then
                        "var(--warning, #d98a00)"

                    else
                        "var(--success, #2a9d3f)"
            in
            p
                [ testid "tuya-bridge-cloud-usage"
                , attribute "data-calls" (String.fromInt u.calls)
                , attribute "data-budget" (String.fromInt u.budget)
                , attribute "data-paused"
                    (if u.pausedUntil /= Nothing then
                        "true"

                     else
                        "false"
                    )
                , attribute "data-reads-paused"
                    (if readsPaused then
                        "true"

                     else
                        "false"
                    )
                , style "font-size" "12px"
                , style "margin" "10px 0 0"
                , style "color" color
                ]
                [ text
                    ("Tuya cloud API calls today: "
                        ++ String.fromInt u.calls
                        ++ " / "
                        ++ String.fromInt u.budget
                        ++ " ("
                        ++ String.fromInt pct
                        ++ "%)"
                        ++ usageNote (\until -> isoToMillis until |> Maybe.map (TimeFmt.hhmm shared.zone) |> Maybe.withDefault until) u
                    )
                ]
    in
    List.concat
        [ if List.isEmpty d.devices then
            []

          else
            [ div [ style "overflow-x" "auto" ]
                [ table [ class "tbp-table", testid "tuya-bridge-table", style "width" "100%", style "border-collapse" "collapse", style "font-size" "13px" ]
                    [ thead []
                        [ tr [ style "text-align" "left", style "color" secondary ]
                            (List.map (\h -> th [ style "padding" pad ] [ text h ]) [ "Device", "Bridge endpoint", "Proto", "Last reading", "Status" ])
                        ]
                    , tbody []
                        (List.map
                            (\b ->
                                tr [ testid "tuya-bridge-row", attribute "data-device-name" b.name, style "border-top" borderLine ]
                                    [ cell pad [ text b.name ]
                                    , td [ style "padding" pad, style "font-family" "monospace" ] [ text (b.ip ++ ":" ++ String.fromInt b.port_) ]
                                    , cell pad [ text ("v" ++ b.protocolVersion) ]
                                    , td [ style "padding" pad, style "color" secondary ] [ text (bridgeAgo shared.now b.lastSeen) ]
                                    , cell pad
                                        [ span
                                            [ testid "tuya-bridge-status"
                                            , attribute "data-reachable"
                                                (if b.reachable then
                                                    "true"

                                                 else
                                                    "false"
                                                )
                                            , style "color"
                                                (if b.reachable then
                                                    "var(--success, #2a9d3f)"

                                                 else
                                                    "var(--danger, #d33)"
                                                )
                                            , style "white-space" "nowrap"
                                            ]
                                            [ text
                                                (if b.reachable then
                                                    "● reachable"

                                                 else
                                                    "○ unreachable"
                                                )
                                            ]
                                        ]
                                    ]
                            )
                            d.devices
                        )
                    ]
                ]
            ]
        , case d.cloudUsage of
            Just u ->
                [ usageView u ]

            Nothing ->
                []
        , if List.isEmpty d.cloud then
            []

          else
            let
                n =
                    List.length d.cloud
            in
            [ p [ testid "tuya-bridge-cloud-summary", style "font-size" "12px", style "color" secondary, style "margin" "10px 0 0" ]
                [ text
                    (String.fromInt n
                        ++ " other Tuya device"
                        ++ (if n == 1 then
                                ""

                            else
                                "s"
                           )
                        ++ " still on cloud (offline / no local key): "
                        ++ String.join ", " d.cloud
                    )
                ]
            ]
        ]



-- Servers


type alias BridgedItem =
    { kind : String
    , id : String
    , name : String
    , type_ : String
    , address : String
    , lastSeen : Maybe Int
    , online : Maybe Bool
    }


type alias Host =
    { host : String
    , state : String
    , percent : Maybe Float
    , onAC : Maybe Bool
    , charging : Maybe Bool
    , source : String
    , reportedAt : Maybe Int
    , deviceId : Maybe String
    , bridges : List String
    , bridged : List BridgedItem
    }


type alias Status =
    { threshold : Float, hosts : List Host }


type alias ServersState =
    { data : Maybe Status, error : String, loading : Bool, collapsed : Set String }


type ServersMsg
    = ServersLoaded (Result Http.Error Status)
    | ServersRefresh
    | ServersPoll
    | ToggleHost String
    | EditServer String


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


opt : String -> D.Decoder a -> D.Decoder (Maybe a)
opt k dec =
    D.oneOf [ D.field k (D.nullable dec), D.succeed Nothing ]


hostDecoder : D.Decoder Host
hostDecoder =
    D.succeed Host
        |> andMap (D.field "host" D.string)
        |> andMap (D.oneOf [ D.field "state" D.string, D.succeed "unknown" ])
        |> andMap (opt "percent" D.float)
        |> andMap (opt "onAC" D.bool)
        |> andMap (opt "charging" D.bool)
        |> andMap (D.oneOf [ D.field "source" D.string, D.succeed "push" ])
        |> andMap (opt "reportedAt" D.int)
        |> andMap (opt "deviceId" D.string)
        |> andMap (D.oneOf [ D.field "bridges" (D.list D.string), D.succeed [] ])
        |> andMap
            (D.oneOf
                [ D.field "bridged"
                    (D.list
                        (D.succeed BridgedItem
                            |> andMap (D.field "kind" D.string)
                            |> andMap (D.field "id" D.string)
                            |> andMap (D.field "name" D.string)
                            |> andMap (D.oneOf [ D.field "type" D.string, D.succeed "" ])
                            |> andMap (D.oneOf [ D.field "address" D.string, D.succeed "" ])
                            |> andMap (opt "lastSeen" D.int)
                            |> andMap (opt "online" D.bool)
                        )
                    )
                , D.succeed []
                ]
            )


statusDecoder : D.Decoder Status
statusDecoder =
    D.map2 Status
        (D.oneOf [ D.field "threshold" D.float, D.succeed 80 ])
        (D.oneOf [ D.field "hosts" (D.list hostDecoder), D.succeed [] ])


pollServers : ServersMsg
pollServers =
    ServersPoll


initServers : ( ServersState, Cmd ServersMsg )
initServers =
    ( { data = Nothing, error = "", loading = True, collapsed = Set.empty }, Api.getJson "/api/server-power" statusDecoder ServersLoaded )


{-| `EditServer id` is for the page (open the device form); it returns the id.
-}
updateServers : ServersMsg -> ServersState -> ( ServersState, Cmd ServersMsg, Maybe String )
updateServers msg st =
    case msg of
        ServersLoaded (Ok d) ->
            ( { st | data = Just d, error = "", loading = False }, Cmd.none, Nothing )

        ServersLoaded (Err e) ->
            ( { st | error = Api.errorMessage e, loading = False }, Cmd.none, Nothing )

        ServersRefresh ->
            ( { st | loading = True }, Api.getJson "/api/server-power" statusDecoder ServersLoaded, Nothing )

        ServersPoll ->
            ( st, Api.getJson "/api/server-power" statusDecoder ServersLoaded, Nothing )

        ToggleHost h ->
            ( { st
                | collapsed =
                    if Set.member h st.collapsed then
                        Set.remove h st.collapsed

                    else
                        Set.insert h st.collapsed
              }
            , Cmd.none
            , Nothing
            )

        EditServer id ->
            ( st, Cmd.none, Just id )


ok_ : String
ok_ =
    "var(--success, #2a9d3f)"


bad : String
bad =
    "var(--danger, #d33)"


warn : String
warn =
    "var(--warning, #d98a00)"


serverAgo : Int -> Maybe Int -> String
serverAgo now ts =
    case ts of
        Nothing ->
            "never"

        Just t ->
            if t == 0 then
                "never"

            else
                let
                    s =
                        max 0 (DA.jsRound (toFloat (now - t) / 1000))

                    m =
                        DA.jsRound (toFloat s / 60)

                    h =
                        DA.jsRound (toFloat m / 60)
                in
                if s < 90 then
                    "just now"

                else if m < 90 then
                    String.fromInt m ++ "m ago"

                else if h < 48 then
                    String.fromInt h ++ "h ago"

                else
                    String.fromInt (DA.jsRound (toFloat h / 24)) ++ "d ago"


stateLabel : String -> ( String, String )
stateLabel s =
    case s of
        "ok" ->
            ( "online", ok_ )

        "low" ->
            ( "battery low", warn )

        "offline" ->
            ( "offline", bad )

        _ ->
            ( "no data", secondary )


plural : Int -> String -> String
plural n w =
    if n == 1 then
        w

    else
        w ++ "s"


serverCard : Shared -> Float -> Set String -> Host -> Html ServersMsg
serverCard shared threshold collapsed h =
    let
        ( stLabel, stColor ) =
            stateLabel h.state

        pct =
            Maybe.withDefault 0 h.percent

        items =
            h.bridged

        down =
            List.length (List.filter (\i -> i.online == Just False) items)

        power =
            if h.charging == Just True then
                "⚡ charging"

            else if h.onAC == Just True then
                "🔌 on power"

            else if h.onAC == Just False then
                "🔋 on battery"

            else
                ""

        barColor =
            if h.state == "offline" then
                secondary

            else if pct < threshold then
                warn

            else
                ok_

        isOpen =
            not (Set.member h.host collapsed)

        tid s =
            testid ("server-card-" ++ h.host ++ s)

        numStr x =
            String.fromFloat x

        via =
            if List.isEmpty h.bridges then
                ""

            else
                " · via " ++ String.join ", " h.bridges

        pad =
            "4px 8px"
    in
    div [ testid ("server-card-" ++ h.host), attribute "data-state" h.state, style "border-top" borderLine, style "padding" "10px 0" ]
        [ div [ style "display" "flex", style "flex-wrap" "wrap", style "align-items" "center", style "gap" "6px 12px" ]
            ([ strong [ style "font-size" "14px", style "min-width" "100px" ] [ text ("🖥️ " ++ h.host) ]
             , div
                [ title ("Alert below " ++ numStr threshold ++ "%")
                , style "position" "relative"
                , style "flex" "1 1 160px"
                , style "max-width" "260px"
                , style "height" "16px"
                , style "background" "var(--bg-primary)"
                , style "border" borderLine
                , style "border-radius" "4px"
                , style "overflow" "hidden"
                ]
                [ div [ style "width" (numStr pct ++ "%"), style "height" "100%", style "background" barColor, style "opacity" "0.85" ] []
                , div [ style "position" "absolute", style "top" "0", style "bottom" "0", style "left" (numStr threshold ++ "%"), style "border-left" ("2px dashed " ++ secondary) ] []
                , span [ tid "-pct", style "position" "absolute", style "inset" "0", style "display" "grid", style "place-items" "center", style "font-size" "11px", style "font-weight" "700" ]
                    [ text (h.percent |> Maybe.map (\x -> numStr x ++ "%") |> Maybe.withDefault "—") ]
                ]
             , span [ tid "-power", style "font-size" "12px" ] [ text power ]
             , span [ tid "-state", style "font-size" "12px", style "color" stColor, style "white-space" "nowrap" ]
                [ text
                    ((if h.state == "offline" then
                        "○"

                      else
                        "●"
                     )
                        ++ " "
                        ++ stLabel
                    )
                ]
             , span [ style "font-size" "12px", style "color" secondary ]
                [ text
                    ((if h.source == "local" then
                        "read locally"

                      else
                        "reported"
                     )
                        ++ " "
                        ++ serverAgo shared.now h.reportedAt
                    )
                ]
             ]
                ++ (case h.deviceId of
                        Just id ->
                            [ button
                                [ attribute "type" "button"
                                , class "dm-btn dm-btn-sm"
                                , tid "-edit"
                                , onClick (EditServer id)
                                , style "font-size" "12px"
                                , style "padding" "2px 8px"
                                , style "margin-left" "auto"
                                ]
                                [ text "Edit bridges" ]
                            ]

                        Nothing ->
                            []
                   )
            )
        , if List.isEmpty items then
            div [ style "font-size" "12px", style "color" secondary, style "padding-top" "4px" ]
                [ text
                    ("Bridges nothing"
                        ++ (if List.isEmpty h.bridges then
                                ""

                            else
                                " (via " ++ String.join ", " h.bridges ++ ")"
                           )
                        ++ "."
                    )
                ]

          else
            let
                n =
                    List.length items
            in
            div []
                [ button
                    [ attribute "type" "button"
                    , tid "-toggle"
                    , onClick (ToggleHost h.host)
                    , style "background" "none"
                    , style "border" "0"
                    , style "padding" "6px 0 2px"
                    , style "color" secondary
                    , style "font-size" "12px"
                    , style "cursor" "pointer"
                    ]
                    ([ text
                        ((if isOpen then
                            "▾"

                          else
                            "▸"
                         )
                            ++ " Bridges "
                        )
                     , span [ tid "-count" ] [ text (String.fromInt n) ]
                     , text (" " ++ plural n "device" ++ " / " ++ plural n "service")
                     ]
                        ++ (if down > 0 then
                                [ span [ tid "-down", style "color" bad ] [ text (" — " ++ String.fromInt down ++ " offline") ] ]

                            else
                                []
                           )
                        ++ (if via /= "" then
                                [ span [] [ text via ] ]

                            else
                                []
                           )
                    )
                , if isOpen then
                    div [ style "overflow-x" "auto" ]
                        [ table [ tid "-table", style "width" "100%", style "border-collapse" "collapse", style "font-size" "13px" ]
                            [ thead []
                                [ tr [ style "text-align" "left", style "color" secondary ]
                                    [ th [ style "padding" pad ] [ text "Through this server" ]
                                    , th [ class "sp-col-addr", style "padding" pad ] [ text "Address" ]
                                    , th [ class "sp-col-last", style "padding" pad ] [ text "Last reading" ]
                                    , th [ style "padding" pad ] [ text "Status" ]
                                    ]
                                ]
                            , tbody []
                                (List.map
                                    (\i ->
                                        let
                                            onlineStr =
                                                case i.online of
                                                    Just True ->
                                                        "true"

                                                    Just False ->
                                                        "false"

                                                    Nothing ->
                                                        "undefined"
                                        in
                                        tr [ testid "server-bridged-row", attribute "data-name" i.name, attribute "data-online" onlineStr, style "border-top" borderLine ]
                                            [ td [ style "padding" pad ]
                                                [ span [ style "margin-right" "6px" ]
                                                    [ text
                                                        (if i.kind == "service" then
                                                            "🧩"

                                                         else
                                                            DA.deviceIcon i.name i.type_
                                                        )
                                                    ]
                                                , text i.name
                                                , span [ class "sp-addr-inline", style "font-family" "monospace", style "font-size" "11px", style "color" secondary ] [ text i.address ]
                                                ]
                                            , td [ class "sp-col-addr", style "padding" pad, style "font-family" "monospace", style "font-size" "12px", style "white-space" "nowrap" ] [ text i.address ]
                                            , td [ class "sp-col-last", style "padding" pad, style "color" secondary ]
                                                [ text
                                                    (if i.kind == "device" then
                                                        serverAgo shared.now i.lastSeen

                                                     else
                                                        "service"
                                                    )
                                                ]
                                            , td
                                                [ testid "server-bridged-status"
                                                , style "padding" pad
                                                , style "white-space" "nowrap"
                                                , style "color"
                                                    (case i.online of
                                                        Just False ->
                                                            bad

                                                        Just True ->
                                                            ok_

                                                        Nothing ->
                                                            secondary
                                                    )
                                                ]
                                                [ text
                                                    (case i.online of
                                                        Just False ->
                                                            "○ offline"

                                                        Just True ->
                                                            "● online"

                                                        Nothing ->
                                                            "—"
                                                    )
                                                ]
                                            ]
                                    )
                                    items
                                )
                            ]
                        ]

                  else
                    text ""
                ]
        ]


viewServers : Shared -> ServersState -> Html ServersMsg
viewServers shared st =
    let
        hidden =
            case st.data of
                Just d ->
                    not st.loading && st.error == "" && List.isEmpty d.hosts

                Nothing ->
                    False
    in
    if hidden then
        text ""

    else
        div (testid "servers-panel" :: panelStyle)
            ([ div [ style "display" "flex", style "align-items" "center", style "justify-content" "space-between", style "gap" "12px" ]
                [ div [ style "display" "flex", style "align-items" "center", style "gap" "8px" ]
                    ([ span [ style "font-size" "16px" ] [ text "🖥️" ]
                     , strong [] [ text "Servers" ]
                     ]
                        ++ (case st.data of
                                Just d ->
                                    [ span [ style "font-size" "12px", style "color" secondary ] [ text ("alert below " ++ String.fromFloat d.threshold ++ "% · Settings → Server Battery") ] ]

                                Nothing ->
                                    []
                           )
                    )
                , button [ class "dm-btn", testid "servers-refresh", onClick ServersRefresh, style "font-size" "12px", style "padding" "4px 10px" ]
                    [ text
                        (if st.loading then
                            "Checking…"

                         else
                            "Refresh"
                        )
                    ]
                ]
             , p [ style "font-size" "12px", style "color" secondary, style "margin" "6px 0 4px" ]
                [ text "The homelab laptops and what goes through each one — if a server dies, everything it bridges goes offline with it." ]
             ]
                ++ (if st.error /= "" then
                        [ div [ testid "servers-error", style "color" bad, style "font-size" "13px" ] [ text st.error ] ]

                    else
                        []
                   )
                ++ (case st.data of
                        Just d ->
                            List.map (serverCard shared d.threshold st.collapsed) d.hosts

                        Nothing ->
                            []
                   )
            )
