module Main exposing (main)

import Api exposing (Device, LiveConfig, Readings)
import Browser
import Browser.Navigation as Nav
import Dict exposing (Dict)
import Html exposing (Html, button, div, main_, nav, span, text)
import Html.Attributes exposing (attribute, class, classList, disabled, style, title)
import Html.Events exposing (onClick)
import Http
import I18n exposing (I18n)
import Json.Decode as D
import Json.Encode as E
import Pages.Events as Events
import Ports
import Route exposing (Tab(..))
import Svg
import Svg.Attributes as SA
import Task
import Time
import TimeFmt
import Url exposing (Url)



-- FLAGS / MODEL


type alias Flags =
    { kiosk : Bool
    , storage : Dict String String
    , navigatorLang : String
    , locales : ( Dict String String, Dict String String )
    }


flagsDecoder : D.Decoder Flags
flagsDecoder =
    D.map4 Flags
        (D.oneOf [ D.field "kiosk" D.bool, D.succeed False ])
        (D.oneOf [ D.field "storage" (D.dict D.string), D.succeed Dict.empty ])
        (D.oneOf [ D.field "navigatorLang" D.string, D.succeed "" ])
        (D.oneOf [ D.field "locales" I18n.decoder, D.succeed ( Dict.empty, Dict.empty ) ])


type alias Model =
    { key : Nav.Key
    , tab : Tab
    , kiosk : Bool
    , i18n : I18n
    , theme : String
    , collapsed : Bool
    , devices : List Device
    , devicesLoaded : Bool
    , readings : Readings
    , live : Maybe LiveConfig
    , connected : Bool
    , watched : List String
    , timezone : Maybe String
    , localZone : Time.Zone
    , demoMode : Bool
    , demoSession : Bool
    , leavingDemo : Bool
    , firstRunChecked : Bool
    , events : Events.Model
    }


main : Program D.Value Model Msg
main =
    Browser.application
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        , onUrlRequest = LinkClicked
        , onUrlChange = UrlChanged
        }


init : D.Value -> Url -> Nav.Key -> ( Model, Cmd Msg )
init raw url key =
    let
        flags =
            D.decodeValue flagsDecoder raw
                |> Result.withDefault { kiosk = False, storage = Dict.empty, navigatorLang = "", locales = ( Dict.empty, Dict.empty ) }

        i18n =
            I18n.init (Dict.get "nunsolar-locale" flags.storage) flags.navigatorLang flags.locales

        tab =
            Route.fromPath url.path

        ( events, eventsCmd ) =
            Events.init

        model =
            { key = key
            , tab = tab
            , kiosk = flags.kiosk
            , i18n = i18n
            , theme = Dict.get "nunsolar-theme" flags.storage |> Maybe.withDefault "dark"
            , collapsed = False
            , devices = []
            , devicesLoaded = False
            , readings = Dict.empty
            , live = Nothing
            , connected = False
            , watched = []
            , timezone = Nothing
            , localZone = Time.utc
            , demoMode = False
            , demoSession = False
            , leavingDemo = False
            , firstRunChecked = False
            , events = events
            }
    in
    ( model
    , Cmd.batch
        [ Api.getDevices DevicesLoaded
        , Api.getLatest LatestLoaded
        , Api.getLiveConfig LiveConfigLoaded
        , Api.getJson "/api/system/status" statusDecoder StatusLoaded
        , Api.getJson "/api/demo-session" (D.field "active" D.bool) DemoSessionLoaded
        , Task.perform GotZone Time.here
        , Ports.setTitle (titleFor tab)
        , Ports.setLang (I18n.localeCode i18n.locale)
        , Cmd.map EventsMsg eventsCmd
        ]
    )


statusDecoder : D.Decoder ( Maybe String, Bool )
statusDecoder =
    D.map2 Tuple.pair
        (D.maybe (D.field "timezone" D.string))
        (D.oneOf [ D.field "demo" D.bool, D.succeed False ])



-- NAVIGATION


type alias NavItem =
    { tab : Tab, id : String, icon : String, label : String, description : String }


navGroups : List ( String, List NavItem )
navGroups =
    [ ( "Monitor"
      , [ NavItem EnergyFlow "energyflow" "M13 10V3L4 14h7v7l9-11h-7z M3 20h4 M17 20h4" "Energy Flow" "Live flow & storage"
        , NavItem Dashboard "dashboard" "M3 12l2-2m0 0l7-7 7 7M5 10v10a1 1 0 001 1h3m10-11l2 2m-2-2v10a1 1 0 01-1 1h-3m-6 0a1 1 0 001-1v-4a1 1 0 011-1h2a1 1 0 011 1v4a1 1 0 001 1m-6 0h6" "Dashboard" "Energy overview"
        , NavItem Central "central" "M9 20l-5.447-2.724A1 1 0 013 16.382V5.618a1 1 0 011.447-.894L9 7m0 13l6-3m-6 3V7m6 10l4.553 2.276A1 1 0 0021 18.382V7.618a1 1 0 00-.553-.894L15 4m0 13V4m0 0L9 7m6-3v13" "Central Dashboard" "Map-first one view"
        , NavItem DeviceMap "devicemap" "M17.657 16.657L13.414 20.9a2 2 0 01-2.827 0l-4.244-4.243a8 8 0 1111.314 0zM15 11a3 3 0 11-6 0 3 3 0 016 0z" "Device Map" "Place devices on the house"
        , NavItem Planner "planner" "M9 7h6m0 10v-3m-3 3h.01M9 17h.01M9 14h.01M12 14h.01M15 11h.01M12 11h.01M9 11h.01M7 21h10a2 2 0 002-2V5a2 2 0 00-2-2H7a2 2 0 00-2 2v14a2 2 0 002 2z" "Solar Planner" "Performance analysis"
        , NavItem TvCast "tvcast" "M4 5h16a1 1 0 011 1v10a1 1 0 01-1 1H4a1 1 0 01-1-1V6a1 1 0 011-1z M8 21h8 M12 17v4" "TV" "Show NunSolar on a TV"
        ]
      )
    , ( "Manage"
      , [ NavItem GettingStarted "getting-started" "M5 21V4m0 1h11l-2.5 4L16 13H5" "Getting started" "Connect devices · demo"
        , NavItem Devices "devices" "M9 3v2m6-2v2M9 19v2m6-2v2M5 9H3m2 6H3m18-6h-2m2 6h-2M7 19h10a2 2 0 002-2V7a2 2 0 00-2-2H7a2 2 0 00-2 2v10a2 2 0 002 2zM9 9h6v6H9V9z" "Devices" "Hardware setup"
        , NavItem Library "library" "M12 6.253v13m0-13C10.832 5.477 9.246 5 7.5 5S4.168 5.477 3 6.253v13C4.168 18.477 5.754 18 7.5 18s3.332.477 4.5 1.253m0-13C13.168 5.477 14.754 5 16.5 5c1.747 0 3.332.477 4.5 1.253v13C19.832 18.477 18.247 18 16.5 18c-1.746 0-3.332.477-4.5 1.253" "Offgrid Library" "Equipment manuals & Q&A"
        , NavItem Cameras "cameras" "M15 10l4.553-2.276A1 1 0 0121 8.618v6.764a1 1 0 01-1.447.894L15 14M5 18h8a2 2 0 002-2V8a2 2 0 00-2-2H5a2 2 0 00-2 2v8a2 2 0 002 2z" "Cameras" "Live view & events"
        , NavItem Rules "rules" "M10.325 4.317c.426-1.756 2.924-1.756 3.35 0a1.724 1.724 0 002.573 1.066c1.543-.94 3.31.826 2.37 2.37a1.724 1.724 0 001.066 2.573c1.756.426 1.756 2.924 0 3.35a1.724 1.724 0 00-1.066 2.573c.94 1.543-.826 3.31-2.37 2.37a1.724 1.724 0 00-2.573 1.066c-.426 1.756-2.924 1.756-3.35 0a1.724 1.724 0 00-2.573-1.066c-1.543.94-3.31-.826-2.37-2.37a1.724 1.724 0 00-1.066-2.573c-1.756-.426-1.756-2.924 0-3.35a1.724 1.724 0 001.066-2.573c-.94-1.543.826-3.31 2.37-2.37.996.608 2.296.07 2.572-1.065z M15 12a3 3 0 11-6 0 3 3 0 016 0z" "Automation" "Rules & triggers"
        , NavItem Events "events" "M9 5H7a2 2 0 00-2 2v12a2 2 0 002 2h10a2 2 0 002-2V7a2 2 0 00-2-2h-2M9 5a2 2 0 002 2h2a2 2 0 002-2M9 5a2 2 0 012-2h2a2 2 0 012 2m-3 7h3m-3 4h3m-6-4h.01M9 16h.01" "Events" "Activity log"
        , NavItem Settings "settings" "M12 6V4m0 2a2 2 0 100 4m0-4a2 2 0 110 4m-6 8a2 2 0 100-4m0 4a2 2 0 110-4m0 4v2m0-6V4m6 6v10m6-2a2 2 0 100-4m0 4a2 2 0 110-4m0 4v2m0-6V4" "Settings" "Configuration"
        ]
      )
    ]


labelFor : Tab -> Maybe String
labelFor tab =
    if tab == AddDevice then
        Just "Add devices"

    else
        navGroups |> List.concatMap Tuple.second |> List.filter (\i -> i.tab == tab) |> List.head |> Maybe.map .label


titleFor : Tab -> String
titleFor tab =
    case labelFor tab of
        Just l ->
            l ++ " · NunSolar"

        Nothing ->
            "NunSolar - Solar Dashboard"


isUserDevice : Device -> Bool
isUserDevice d =
    d.kind /= "virtual" && d.kind /= "server"



-- UPDATE


type Msg
    = LinkClicked Browser.UrlRequest
    | UrlChanged Url
    | Navigate Tab
    | ToggleSidebar
    | SetTheme String
    | SetLocale I18n.Locale
    | DevicesLoaded (Result Http.Error (List Device))
    | LatestLoaded (Result Http.Error Readings)
    | LiveConfigLoaded (Result Http.Error LiveConfig)
    | StatusLoaded (Result Http.Error ( Maybe String, Bool ))
    | DemoSessionLoaded (Result Http.Error Bool)
    | LeaveDemo
    | LeftDemo (Result Http.Error ())
    | LiveStatus Bool
    | LiveMessage D.Value
    | PollTick Time.Posix
    | GotZone Time.Zone
    | Ignored (Result Http.Error ())
    | EventsMsg Events.Msg


sanitizeKey : String -> String
sanitizeKey id =
    String.map
        (\c ->
            if Char.isAlphaNum c || String.contains (String.fromChar c) "-_.:" then
                c

            else
                '_'
        )
        id


readingKeys : Model -> List String
readingKeys model =
    case model.live of
        Just l ->
            List.map (\d -> l.prefix ++ "readings." ++ sanitizeKey d.id) model.devices

        Nothing ->
            []


{-| Watch the reading key of every device not watched yet.
-}
watchNew : Model -> ( Model, Cmd Msg )
watchNew model =
    let
        fresh =
            List.filter (\k -> not (List.member k model.watched)) (readingKeys model)
    in
    if List.isEmpty fresh then
        ( model, Cmd.none )

    else
        ( { model | watched = model.watched ++ fresh }, Ports.liveWatch fresh )


goTo : Tab -> Model -> ( Model, Cmd Msg )
goTo tab model =
    let
        ( entered, cmd ) =
            enterTab tab { model | tab = tab }
    in
    ( entered
    , Cmd.batch
        [ if Route.toPath tab /= Route.toPath model.tab then
            Nav.pushUrl model.key (Route.toPath tab)

          else
            Cmd.none
        , Ports.setTitle (titleFor tab)
        , cmd
        ]
    )


{-| Data a page loads each time it is opened.
-}
enterTab : Tab -> Model -> ( Model, Cmd Msg )
enterTab tab model =
    case tab of
        Events ->
            let
                ( e, c ) =
                    Events.init
            in
            ( { model | events = e }, Cmd.map EventsMsg c )

        _ ->
            ( model, Cmd.none )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        LinkClicked (Browser.Internal url) ->
            goTo (Route.fromPath url.path) model

        LinkClicked (Browser.External href) ->
            ( model, Nav.load href )

        UrlChanged url ->
            let
                tab =
                    Route.fromPath url.path
            in
            if tab == model.tab then
                ( model, Cmd.none )

            else
                let
                    ( entered, cmd ) =
                        enterTab tab { model | tab = tab }
                in
                ( entered, Cmd.batch [ Ports.setTitle (titleFor tab), cmd ] )

        Navigate tab ->
            goTo tab model

        ToggleSidebar ->
            ( { model | collapsed = not model.collapsed }, Cmd.none )

        SetTheme t ->
            ( { model | theme = t }, Ports.setTheme t )

        SetLocale l ->
            ( { model | i18n = I18n.setLocale l model.i18n }
            , Cmd.batch
                [ Ports.storageSet ( "nunsolar-locale", Just (I18n.localeCode l) )
                , Ports.setLang (I18n.localeCode l)
                , Api.sendJson "PUT" "/api/settings" (E.object [ ( "locale", E.string (I18n.localeCode l) ) ]) (D.succeed ()) Ignored
                ]
            )

        DevicesLoaded (Ok devices) ->
            let
                m1 =
                    { model | devices = devices, devicesLoaded = True }

                -- A new installation (nothing added yet) opens on Getting started, decided once.
                ( m2, firstRunCmd ) =
                    if not model.firstRunChecked then
                        let
                            onHome =
                                model.tab == EnergyFlow || model.tab == Dashboard

                            checked =
                                { m1 | firstRunChecked = True }
                        in
                        if onHome && List.isEmpty (List.filter isUserDevice devices) then
                            ( { checked | tab = GettingStarted }
                            , Cmd.batch [ Nav.replaceUrl model.key (Route.toPath GettingStarted), Ports.setTitle (titleFor GettingStarted) ]
                            )

                        else
                            ( checked, Cmd.none )

                    else
                        ( m1, Cmd.none )

                ( m3, watchCmd ) =
                    watchNew m2
            in
            ( m3, Cmd.batch [ firstRunCmd, watchCmd ] )

        DevicesLoaded (Err _) ->
            ( model, Cmd.none )

        LatestLoaded (Ok latest) ->
            ( { model | readings = Api.mergeLatest latest model.readings }, Cmd.none )

        LatestLoaded (Err _) ->
            ( model, Cmd.none )

        LiveConfigLoaded (Ok cfg) ->
            let
                m =
                    { model | live = Just cfg }

                keys =
                    [ cfg.prefix ++ "devices.rev", cfg.prefix ++ "events.last" ] ++ readingKeys m
            in
            ( { m | watched = keys }
            , Ports.liveConnect
                (E.object
                    [ ( "url", E.string cfg.url )
                    , ( "db", E.string cfg.db )
                    , ( "user", E.string cfg.readUser )
                    , ( "pwd", E.string cfg.readPwd )
                    , ( "keys", E.list E.string keys )
                    ]
                )
            )

        LiveConfigLoaded (Err _) ->
            ( model, Cmd.none )

        StatusLoaded (Ok ( tz, demo )) ->
            ( { model | timezone = tz, demoMode = demo }, Cmd.none )

        StatusLoaded (Err _) ->
            ( model, Cmd.none )

        DemoSessionLoaded (Ok active) ->
            ( { model | demoSession = active }, Cmd.none )

        DemoSessionLoaded (Err _) ->
            ( model, Cmd.none )

        LeaveDemo ->
            ( { model | leavingDemo = True }
            , Api.sendJson "POST" "/api/demo-session/stop" (E.object []) (D.succeed ()) LeftDemo
            )

        LeftDemo _ ->
            -- A full reload: every page forgets the simulated home.
            ( model, Nav.load (Route.toPath GettingStarted) )

        LiveStatus c ->
            ( { model | connected = c }, Cmd.none )

        LiveMessage raw ->
            liveMessage raw model

        PollTick _ ->
            ( model, Cmd.batch [ Api.getLatest LatestLoaded, Api.getDevices DevicesLoaded ] )

        GotZone z ->
            ( { model | localZone = z }, Cmd.none )

        Ignored _ ->
            ( model, Cmd.none )

        EventsMsg m ->
            ( { model | events = Events.update m model.events }, Cmd.none )


liveMessage : D.Value -> Model -> ( Model, Cmd Msg )
liveMessage raw model =
    let
        key =
            D.decodeValue (D.field "key" D.string) raw |> Result.withDefault ""

        value =
            D.decodeValue (D.field "value" D.value) raw |> Result.withDefault E.null

        prefix =
            model.live |> Maybe.map .prefix |> Maybe.withDefault ""
    in
    if key == prefix ++ "devices.rev" then
        ( model, Api.getDevices DevicesLoaded )

    else if key == prefix ++ "events.last" then
        case D.decodeValue Events.eventDecoder value of
            Ok e ->
                ( { model | events = Events.pushLive e model.events }, Cmd.none )

            Err _ ->
                ( model, Cmd.none )

    else
        case D.decodeValue Api.batchDecoder value of
            Ok batch ->
                ( { model | readings = Api.mergeBatch batch model.readings }, Cmd.none )

            Err _ ->
                ( model, Cmd.none )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Ports.liveStatus LiveStatus
        , Ports.liveMessage LiveMessage
        , Time.every 30000 PollTick
        ]



-- VIEW


testid : String -> Html.Attribute msg
testid =
    attribute "data-testid"


navIcon : String -> Html msg
navIcon path =
    Svg.svg [ SA.width "20", SA.height "20", SA.viewBox "0 0 24 24", SA.fill "none", SA.stroke "currentColor", SA.strokeWidth "1.5", SA.strokeLinecap "round", SA.strokeLinejoin "round" ]
        [ Svg.path [ SA.d path ] [] ]


brandIcon : Html msg
brandIcon =
    Svg.svg [ SA.width "24", SA.height "24", SA.viewBox "0 0 24 24", SA.fill "none", SA.stroke "#f59e0b", SA.strokeWidth "2", SA.strokeLinecap "round", SA.strokeLinejoin "round" ]
        [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "5" ] []
        , Svg.line [ SA.x1 "12", SA.y1 "1", SA.x2 "12", SA.y2 "3" ] []
        , Svg.line [ SA.x1 "12", SA.y1 "21", SA.x2 "12", SA.y2 "23" ] []
        , Svg.line [ SA.x1 "4.22", SA.y1 "4.22", SA.x2 "5.64", SA.y2 "5.64" ] []
        , Svg.line [ SA.x1 "18.36", SA.y1 "18.36", SA.x2 "19.78", SA.y2 "19.78" ] []
        , Svg.line [ SA.x1 "1", SA.y1 "12", SA.x2 "3", SA.y2 "12" ] []
        , Svg.line [ SA.x1 "21", SA.y1 "12", SA.x2 "23", SA.y2 "12" ] []
        , Svg.line [ SA.x1 "4.22", SA.y1 "19.78", SA.x2 "5.64", SA.y2 "18.36" ] []
        , Svg.line [ SA.x1 "18.36", SA.y1 "5.64", SA.x2 "19.78", SA.y2 "4.22" ] []
        ]


view : Model -> Browser.Document Msg
view model =
    { title = titleFor model.tab
    , body =
        [ div [ classList [ ( "app-layout", True ), ( "app-layout--kiosk", model.kiosk ) ] ]
            ((if model.kiosk then
                []

              else
                [ sidebar model ]
             )
                ++ [ main_
                        [ classList
                            [ ( "main-content", True )
                            , ( "main-content--wide", List.member model.tab [ EnergyFlow, Central, DeviceMap ] )
                            ]
                        ]
                        [ page model ]
                   ]
            )
        ]
    }


demoBadge : Model -> Html Msg
demoBadge model =
    let
        t =
            I18n.t model.i18n

        label =
            [ span [ class "ob-demo-long" ] [ text (t "onboarding.demo.badge") ]
            , span [ class "ob-demo-short", attribute "aria-hidden" "true" ] [ text "Demo" ]
            ]
    in
    if model.demoSession then
        button
            [ class "ob-demo-badge is-exit"
            , testid "demo-badge"
            , disabled model.leavingDemo
            , title (t "onboarding.gs.demo.exit")
            , attribute "aria-label" (t "onboarding.demo.badge" ++ ": " ++ t "onboarding.gs.demo.exit")
            , attribute "type" "button"
            , onClick LeaveDemo
            ]
            (label ++ [ span [ class "ob-demo-exit", testid "demo-exit" ] [ text "✕ ", span [ class "ob-demo-long" ] [ text (t "onboarding.gs.demo.exitShort") ] ] ])

    else if model.demoMode then
        div [ class "ob-demo-badge", testid "demo-badge", title (t "onboarding.demo.note"), attribute "aria-label" (t "onboarding.demo.badge") ] label

    else
        text ""


sidebar : Model -> Html Msg
sidebar model =
    nav [ classList [ ( "sidebar", True ), ( "collapsed", model.collapsed ) ] ]
        [ div [ class "sidebar-header" ]
            [ div [ class "sidebar-brand" ]
                (brandIcon
                    :: (if model.collapsed then
                            []

                        else
                            [ span [ class "sidebar-title" ] [ text "NunSolar" ] ]
                       )
                )
            , button
                [ class "sidebar-toggle"
                , onClick ToggleSidebar
                , title
                    (if model.collapsed then
                        "Expand"

                     else
                        "Collapse"
                    )
                ]
                [ Svg.svg [ SA.width "16", SA.height "16", SA.viewBox "0 0 24 24", SA.fill "none", SA.stroke "currentColor", SA.strokeWidth "2", SA.strokeLinecap "round", SA.strokeLinejoin "round" ]
                    [ Svg.path
                        [ SA.d
                            (if model.collapsed then
                                "M9 18l6-6-6-6"

                             else
                                "M15 18l-6-6 6-6"
                            )
                        ]
                        []
                    ]
                ]
            ]
        , demoBadge model
        , div [ class "sidebar-nav" ]
            (List.map
                (\( groupTitle, items ) ->
                    div [ class "sidebar-group" ]
                        ((if model.collapsed then
                            []

                          else
                            [ div [ class "sidebar-group-title" ] [ text groupTitle ] ]
                         )
                            ++ List.map (navButton model) items
                        )
                )
                navGroups
            )
        , div [ class "sidebar-footer" ]
            [ localeToggle model
            , themeToggle model
            , div [ classList [ ( "sidebar-status", True ), ( "offline", not model.connected ) ] ]
                (div [ classList [ ( "status-dot", True ), ( "offline", not model.connected ) ] ] []
                    :: (if model.collapsed then
                            []

                        else
                            [ span []
                                [ text
                                    (if model.connected then
                                        "Connected"

                                     else
                                        "Reconnecting..."
                                    )
                                ]
                            ]
                       )
                )
            ]
        ]


navButton : Model -> NavItem -> Html Msg
navButton model item =
    let
        active =
            model.tab == item.tab || (item.tab == Devices && model.tab == AddDevice)
    in
    button
        ([ classList [ ( "sidebar-item", True ), ( "active", active ) ]
         , onClick (Navigate item.tab)
         , testid ("sidebar-item-" ++ item.id)
         ]
            ++ (if model.collapsed then
                    [ title (item.label ++ " — " ++ item.description) ]

                else
                    []
               )
        )
        (navIcon item.icon
            :: (if model.collapsed then
                    []

                else
                    [ div [ class "sidebar-item-text" ]
                        [ span [ class "sidebar-item-label" ] [ text item.label ]
                        , span [ class "sidebar-item-desc" ] [ text item.description ]
                        ]
                    ]
               )
        )


toggleStyle : List (Html.Attribute msg)
toggleStyle =
    [ style "display" "flex", style "gap" "2px", style "background" "var(--bg-card)", style "border-radius" "6px", style "padding" "2px", style "margin-bottom" "8px", style "justify-content" "center" ]


pill : Bool -> String -> Int -> List (Html.Attribute msg)
pill on activeBg fontSize =
    [ style "padding" "4px 8px"
    , style "border" "none"
    , style "border-radius" "4px"
    , style "cursor" "pointer"
    , style "font-size" (String.fromInt fontSize ++ "px")
    , style "background"
        (if on then
            activeBg

         else
            "transparent"
        )
    , style "color"
        (if on then
            "white"

         else
            "var(--text-secondary)"
        )
    ]


localeToggle : Model -> Html Msg
localeToggle model =
    let
        is l =
            model.i18n.locale == l
    in
    div (class "locale-toggle" :: testid "locale-toggle" :: toggleStyle)
        [ button ([ testid "locale-btn-en", onClick (SetLocale I18n.En), title "English", style "font-weight" "600" ] ++ pill (is I18n.En) "var(--accent-solar)" 11) [ text "EN" ]
        , button ([ testid "locale-btn-pt", onClick (SetLocale I18n.PtBR), title "Português (Brasil)", style "font-weight" "600" ] ++ pill (is I18n.PtBR) "var(--accent-solar)" 11) [ text "PT" ]
        ]


themeToggle : Model -> Html Msg
themeToggle model =
    div (class "theme-toggle" :: testid "theme-toggle" :: toggleStyle)
        [ button ([ onClick (SetTheme "light"), title "Light mode", testid "theme-btn-light" ] ++ pill (model.theme == "light") "var(--accent-solar)" 14) [ text "☀️" ]
        , button ([ onClick (SetTheme "auto"), title "Auto (system)", testid "theme-btn-auto", style "font-weight" "600" ] ++ pill (model.theme == "auto") "var(--accent-grid)" 11)
            [ text
                (if model.collapsed then
                    "A"

                 else
                    "Auto"
                )
            ]
        , button ([ onClick (SetTheme "dark"), title "Dark mode", testid "theme-btn-dark" ] ++ pill (model.theme == "dark") "#475569" 14) [ text "🌙" ]
        ]


zone : Model -> Time.Zone
zone model =
    TimeFmt.zoneFor model.timezone model.localZone


{-| Pages not ported yet show their container, so the shell can be tested.
-}
page : Model -> Html Msg
page model =
    case model.tab of
        Events ->
            Html.map EventsMsg (Events.view (zone model) model.events)

        EnergyFlow ->
            div [ class "ef-page", testid "energy-flow-page" ] [ div [ class "loading" ] [ text "Energy Flow" ] ]

        Dashboard ->
            div [ class "efh-container", testid "efh-container" ] [ div [ class "loading" ] [ text "Dashboard" ] ]

        Devices ->
            div [ class "dm-container" ] [ div [ class "loading" ] [ text "Devices" ] ]

        Rules ->
            div [ class "rules-section" ] [ div [ class "loading" ] [ text "Automation" ] ]

        Settings ->
            div [ class "settings-page" ] [ div [ class "loading" ] [ text "Settings" ] ]

        _ ->
            div [ class "loading" ] [ text (labelFor model.tab |> Maybe.withDefault "") ]
