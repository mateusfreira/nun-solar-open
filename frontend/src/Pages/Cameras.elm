module Pages.Cameras exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Cameras: Nest (WebRTC through Google's SDM API) and Intelbras/ONVIF
(go2rtc player through the server's proxy) live views behind a play button,
the vision counters of each ONVIF camera, and the recent-activity feed.
The live players are custom elements from js/islands/cameras.js.
-}

import Api exposing (Device)
import Dict exposing (Dict)
import Html exposing (Html, button, div, h2, h3, img, node, p, span, strong, text, video)
import Html.Attributes as A exposing (attribute, class, disabled, src, style)
import Html.Events exposing (on, onClick, stopPropagationOn)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Cameras.Counters as Counters exposing (Counter)
import Pages.Cameras.Helpers as H exposing (CameraEvent)
import Pages.Cameras.OnvifForm as OnvifForm
import Shared exposing (Effect(..), Event, Shared, testid)
import Time
import TimeFmt


type alias NestStatus =
    { configured : Bool, connected : Bool }


type alias Discovered =
    { sdmDeviceName : String
    , displayName : String
    , traits : D.Value
    , hasWebRtc : Bool
    , hasClipPreview : Bool
    , hasEventImage : Bool
    , alreadyAdded : Bool
    }


type alias OnvifPlayer =
    { live : Bool, posterTs : Int, posterOk : Bool }


type alias NestPlayer =
    { state : String, error : String, muted : Bool }


type alias Model =
    { showOnvifForm : Bool
    , onvifForm : OnvifForm.Model
    , guided : Bool
    , status : Maybe NestStatus
    , discovered : Maybe (List Discovered)
    , discovering : Bool
    , adding : Maybe String
    , selected : Maybe CameraEvent
    , error : String
    , events : List CameraEvent
    , counters : List Counter
    , countersUi : Counters.Model
    , onvif : Dict String OnvifPlayer
    , nest : Dict String NestPlayer
    , now : Int
    }


cameraTypes : List String
cameraTypes =
    [ "nest_camera", "intelbras_camera" ]


init : Shared -> ( Model, Cmd Msg )
init shared =
    ( { showOnvifForm = False
      , onvifForm = OnvifForm.init
      , guided = False
      , status = Nothing
      , discovered = Nothing
      , discovering = False
      , adding = Nothing
      , selected = Nothing
      , error = ""
      , events = []
      , counters = []
      , countersUi = Counters.init
      , onvif = Dict.empty
      , nest = Dict.empty
      , now = shared.now
      }
    , Cmd.batch
        [ Api.getJson "/api/onboarding/providers" providersDecoder GotProviders
        , Api.getJson "/api/nest/status" statusDecoder GotStatus
        , loadEvents
        , loadCounters
        ]
    )


providersDecoder : D.Decoder Bool
providersDecoder =
    D.field "providers"
        (D.list
            (D.map2 (\id avail -> avail && (id == "intelbras" || id == "nest"))
                (D.field "id" D.string)
                (D.oneOf [ D.field "available" D.bool, D.succeed False ])
            )
        )
        |> D.map (List.any identity)


statusDecoder : D.Decoder NestStatus
statusDecoder =
    D.map2 NestStatus
        (D.oneOf [ D.field "configured" D.bool, D.succeed False ])
        (D.oneOf [ D.field "connected" D.bool, D.succeed False ])


discoveredDecoder : D.Decoder Discovered
discoveredDecoder =
    let
        b f =
            D.oneOf [ D.field f D.bool, D.succeed False ]
    in
    D.map7 Discovered
        (D.field "sdmDeviceName" D.string)
        (D.oneOf [ D.field "displayName" D.string, D.succeed "Nest camera" ])
        (D.oneOf [ D.field "traits" D.value, D.succeed (E.list identity []) ])
        (b "hasWebRtc")
        (b "hasClipPreview")
        (b "hasEventImage")
        (b "alreadyAdded")


loadEvents : Cmd Msg
loadEvents =
    Api.getJson "/api/cameras/events?limit=100" (D.list H.eventDecoder) GotEvents


loadCounters : Cmd Msg
loadCounters =
    Api.getJson "/api/cameras/counters" (D.list Counters.counterDecoder) GotCounters


type Msg
    = GotProviders (Result Http.Error Bool)
    | GotStatus (Result Http.Error NestStatus)
    | GotEvents (Result Http.Error (List CameraEvent))
    | GotCounters (Result Http.Error (List Counter))
    | Poll Time.Posix
    | ToggleOnvifForm
    | Guided
    | FormMsg OnvifForm.Msg
    | CountersMsg Counters.Msg
    | Discover
    | GotDiscovered (Result Http.Error (List Discovered))
    | AddNest Discovered
    | NestAdded String (Result Http.Error ())
    | Select (Maybe CameraEvent)
    | NoOp
    | OnvifPlay String
    | OnvifStop String
    | PosterLoaded String Bool
    | NestPlay String
    | NestStop String
    | NestMute String
    | NestState String String String
    | LiveEvent


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        GotProviders r ->
            ( { model | guided = Result.withDefault False r }, Cmd.none, [] )

        GotStatus r ->
            ( { model | status = Result.toMaybe r }, Cmd.none, [] )

        GotEvents (Ok evs) ->
            ( { model | events = evs }, Cmd.none, [] )

        GotEvents (Err _) ->
            ( model, Cmd.none, [] )

        GotCounters (Ok cs) ->
            ( { model | counters = cs }, Cmd.none, [] )

        GotCounters (Err _) ->
            ( model, Cmd.none, [] )

        Poll t ->
            let
                now =
                    Time.posixToMillis t
            in
            ( { model
                | now = now
                , onvif =
                    Dict.map
                        (\_ p ->
                            if p.live then
                                p

                            else
                                { p | posterTs = now }
                        )
                        model.onvif
              }
            , Cmd.batch [ loadEvents, loadCounters ]
            , []
            )

        LiveEvent ->
            ( model, Cmd.batch [ loadEvents, loadCounters ], [] )

        ToggleOnvifForm ->
            ( { model | showOnvifForm = not model.showOnvifForm, onvifForm = OnvifForm.init }, Cmd.none, [] )

        Guided ->
            ( model, Cmd.none, [ NavigateTo "/devices/add?providers=intelbras,nest" ] )

        FormMsg m ->
            let
                ( f, cmd, outcome ) =
                    OnvifForm.update m model.onvifForm
            in
            case outcome of
                OnvifForm.Stay ->
                    ( { model | onvifForm = f }, Cmd.map FormMsg cmd, [] )

                OnvifForm.Added ->
                    ( { model | onvifForm = OnvifForm.init, showOnvifForm = False }, Cmd.map FormMsg cmd, [ ReloadDevices ] )

                OnvifForm.Cancelled ->
                    ( { model | onvifForm = OnvifForm.init, showOnvifForm = False }, Cmd.none, [] )

        CountersMsg m ->
            let
                ( ui, cmd, changed ) =
                    Counters.update m model.countersUi
            in
            ( { model | countersUi = ui }
            , Cmd.batch
                [ Cmd.map CountersMsg cmd
                , if changed then
                    loadCounters

                  else
                    Cmd.none
                ]
            , []
            )

        Discover ->
            ( { model | discovering = True, error = "" }, Api.getJson "/api/discovery/nest" (D.list discoveredDecoder) GotDiscovered, [] )

        GotDiscovered (Ok list) ->
            ( { model | discovering = False, discovered = Just list }, Cmd.none, [] )

        GotDiscovered (Err e) ->
            ( { model | discovering = False, error = Api.errorMessage e }, Cmd.none, [] )

        AddNest cam ->
            ( { model | adding = Just cam.sdmDeviceName, error = "" }
            , Api.sendJson "POST"
                "/api/devices"
                (E.object
                    [ ( "name", E.string cam.displayName )
                    , ( "type", E.string "nest_camera" )
                    , ( "enabled", E.bool True )
                    , ( "connectionInfo"
                      , E.object
                            [ ( "type", E.string "nest_sdm" )
                            , ( "sdmDeviceName", E.string cam.sdmDeviceName )
                            , ( "traits", cam.traits )
                            , ( "hasWebRtc", E.bool cam.hasWebRtc )
                            , ( "hasClipPreview", E.bool cam.hasClipPreview )
                            , ( "hasEventImage", E.bool cam.hasEventImage )
                            ]
                      )
                    ]
                )
                (D.succeed ())
                (NestAdded cam.sdmDeviceName)
            , []
            )

        NestAdded name (Ok _) ->
            ( { model
                | adding = Nothing
                , discovered =
                    Maybe.map
                        (List.map
                            (\c ->
                                if c.sdmDeviceName == name then
                                    { c | alreadyAdded = True }

                                else
                                    c
                            )
                        )
                        model.discovered
              }
            , Cmd.none
            , [ ReloadDevices ]
            )

        NestAdded _ (Err e) ->
            ( { model | adding = Nothing, error = Api.errorMessage e }, Cmd.none, [] )

        Select ev ->
            ( { model | selected = ev }, Cmd.none, [] )

        NoOp ->
            ( model, Cmd.none, [] )

        OnvifPlay id ->
            ( { model | onvif = Dict.insert id { live = True, posterTs = model.now, posterOk = True } model.onvif }, Cmd.none, [] )

        OnvifStop id ->
            ( { model | onvif = Dict.insert id { live = False, posterTs = shared.now, posterOk = True } model.onvif }, Cmd.none, [] )

        PosterLoaded id okay ->
            let
                p =
                    onvifPlayer model id
            in
            ( { model | onvif = Dict.insert id { p | posterOk = okay } model.onvif }, Cmd.none, [] )

        NestPlay id ->
            ( { model | nest = Dict.insert id { state = "connecting", error = "", muted = True } model.nest }, Cmd.none, [] )

        NestStop id ->
            ( { model | nest = Dict.insert id { state = "idle", error = "", muted = True } model.nest }, Cmd.none, [] )

        NestMute id ->
            let
                p =
                    nestPlayer model id
            in
            ( { model | nest = Dict.insert id { p | muted = not p.muted } model.nest }, Cmd.none, [] )

        NestState id state error ->
            let
                p =
                    nestPlayer model id
            in
            ( { model | nest = Dict.insert id { p | state = state, error = error } model.nest }, Cmd.none, [] )


onvifPlayer : Model -> String -> OnvifPlayer
onvifPlayer model id =
    Dict.get id model.onvif |> Maybe.withDefault { live = False, posterTs = model.now, posterOk = True }


nestPlayer : Model -> String -> NestPlayer
nestPlayer model id =
    Dict.get id model.nest |> Maybe.withDefault { state = "idle", error = "", muted = True }


onEvent : Event -> Maybe Msg
onEvent e =
    if e.kind == "camera_event" then
        Just LiveEvent

    else
        Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.batch
        [ Time.every 30000 Poll
        , Sub.map CountersMsg Counters.subscriptions
        ]



-- VIEW


panel : List (Html.Attribute msg)
panel =
    [ style "background" "var(--bg-secondary)", style "border" "1px solid var(--border)", style "border-radius" "var(--radius)" ]


connString : String -> Device -> String
connString f d =
    Api.connString f d |> Maybe.withDefault ""


connBool : String -> Device -> Bool
connBool f d =
    D.decodeValue (D.field f D.bool) d.connectionInfo |> Result.withDefault False


view : Shared -> Model -> Html Msg
view shared model =
    let
        cameras =
            List.filter (\d -> List.member d.kind cameraTypes) shared.devices

        connected =
            Maybe.map .connected model.status == Just True

        deviceName id =
            shared.devices |> List.filter (\d -> d.id == id) |> List.head |> Maybe.map .name |> Maybe.withDefault id
    in
    div [ testid "cameras-container", class "cam-page" ]
        ([ div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "center", style "flex-wrap" "wrap", style "gap" "8px", style "margin-bottom" "16px" ]
            [ h2 [ style "margin" "0", style "font-size" "20px", style "color" "var(--text-primary)" ] [ text "Cameras" ]
            , div [ style "display" "flex", style "gap" "8px", style "flex-wrap" "wrap" ]
                ((if model.guided then
                    [ button [ class "dm-btn dm-btn-primary", testid "cameras-guided-btn", onClick Guided ] [ text ("+ " ++ Shared.t shared "onboarding.addCamera") ] ]

                  else
                    []
                 )
                    ++ [ button
                            [ class
                                (if model.guided then
                                    "dm-btn "

                                 else
                                    "dm-btn dm-btn-primary"
                                )
                            , testid "onvif-add-btn"
                            , onClick ToggleOnvifForm
                            ]
                            [ text
                                (if model.showOnvifForm then
                                    "Close"

                                 else
                                    "+ Intelbras camera"
                                )
                            ]
                       ]
                    ++ (if connected then
                            [ button [ class "dm-btn dm-btn-primary", testid "cameras-discover-btn", onClick Discover, disabled model.discovering ]
                                [ text
                                    (if model.discovering then
                                        "Searching…"

                                     else
                                        "Discover Nest cameras"
                                    )
                                ]
                            ]

                        else
                            []
                       )
                )
            ]
         ]
            ++ (if model.showOnvifForm then
                    [ Html.map FormMsg (OnvifForm.view model.onvifForm) ]

                else
                    []
               )
            ++ (if model.error /= "" then
                    [ div [ style "padding" "8px 14px", style "border-radius" "var(--radius)", style "margin-bottom" "12px", style "font-size" "13px", style "background" "rgba(239,68,68,0.1)", style "border" "1px solid rgba(239,68,68,0.3)", style "color" "#ef4444" ] [ text model.error ] ]

                else
                    []
               )
            ++ (case model.status of
                    Just st ->
                        if not st.connected && List.isEmpty cameras then
                            [ div (class "dm-empty" :: testid "cameras-setup-prompt" :: style "padding" "24px" :: style "margin-bottom" "16px" :: panel)
                                [ p [ style "font-size" "16px", style "margin-bottom" "8px" ] [ text "Google Nest is not connected" ]
                                , p [ style "color" "var(--text-secondary)", style "font-size" "13px" ]
                                    [ text "Nest cameras are integrated through Google's Smart Device Management API. Configure the credentials and connect your Google account in "
                                    , strong [] [ text "Settings → Google Nest" ]
                                    , text "."
                                    ]
                                ]
                            ]

                        else
                            []

                    Nothing ->
                        []
               )
            ++ (case model.discovered of
                    Just list ->
                        [ div (style "padding" "16px" :: style "margin-bottom" "16px" :: panel)
                            (h3 [ style "margin" "0 0 8px", style "font-size" "15px", style "color" "var(--text-primary)" ] [ text ("Found " ++ String.fromInt (List.length list) ++ " camera(s)") ]
                                :: List.map (viewDiscovered model) list
                            )
                        ]

                    Nothing ->
                        []
               )
            ++ (if List.isEmpty cameras && connected then
                    [ div (class "dm-empty" :: style "padding" "24px" :: style "margin-bottom" "16px" :: panel)
                        [ p [] [ text "No cameras added yet — use ", strong [] [ text "Discover Nest cameras" ], text " or ", strong [] [ text "+ Intelbras camera" ], text " above." ] ]
                    ]

                else
                    []
               )
            ++ [ div [ style "display" "grid", style "grid-template-columns" "repeat(auto-fill, minmax(min(340px, 100%), 1fr))", style "gap" "16px", style "margin-bottom" "24px" ]
                    (List.map (viewCamera shared model) cameras)
               ]
            ++ (if List.isEmpty cameras then
                    []

                else
                    [ div (style "padding" "16px" :: panel)
                        [ h3 [ style "margin" "0 0 12px", style "font-size" "15px", style "color" "var(--text-primary)" ] [ text "Recent activity" ]
                        , if List.isEmpty model.events then
                            p [ testid "camera-events-empty", style "color" "var(--text-secondary)", style "font-size" "13px" ] [ text "No camera events yet." ]

                          else
                            div [ testid "camera-events-list", style "display" "flex", style "flex-direction" "column", style "gap" "6px" ]
                                (List.map (viewEvent shared model deviceName) model.events)
                        ]
                    ]
               )
            ++ (case model.selected of
                    Just ev ->
                        [ viewModal shared ev deviceName ]

                    Nothing ->
                        []
               )
        )


viewDiscovered : Model -> Discovered -> Html Msg
viewDiscovered model cam =
    div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "center", style "padding" "8px 0", style "border-bottom" "1px solid var(--border)" ]
        [ div []
            [ div [ style "color" "var(--text-primary)", style "font-size" "14px" ] [ text ("📷 " ++ cam.displayName) ]
            , div [ style "color" "var(--text-secondary)", style "font-size" "11px" ]
                [ text
                    ((if cam.hasWebRtc then
                        "Live view"

                      else
                        "No live view"
                     )
                        ++ " · "
                        ++ (if cam.hasClipPreview then
                                "Clips"

                            else if cam.hasEventImage then
                                "Snapshots"

                            else
                                "No media"
                           )
                    )
                ]
            ]
        , if cam.alreadyAdded then
            span [ style "color" "#22c55e", style "font-size" "12px" ] [ text "Added ✓" ]

          else
            button [ class "dm-btn dm-btn-sm dm-btn-primary", onClick (AddNest cam), disabled (model.adding == Just cam.sdmDeviceName) ]
                [ text
                    (if model.adding == Just cam.sdmDeviceName then
                        "Adding…"

                     else
                        "Add"
                    )
                ]
        ]


viewCamera : Shared -> Model -> Device -> Html Msg
viewCamera shared model cam =
    let
        online =
            Api.metric cam.id "camera_online" shared.readings |> Maybe.map .value

        lastEvent =
            model.events |> List.filter (\e -> e.deviceId == cam.id) |> List.head

        isIntelbras =
            cam.kind == "intelbras_camera"
    in
    div (class "card" :: testid ("camera-card-" ++ cam.id) :: style "padding" "12px" :: panel)
        ([ div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "center", style "margin-bottom" "8px" ]
            [ span [ style "color" "var(--text-primary)", style "font-size" "15px", style "font-weight" "600" ]
                (text ("📷 " ++ cam.name)
                    :: (if isIntelbras then
                            [ span [ style "margin-left" "8px", style "font-size" "11px", style "font-weight" "400", style "color" "var(--text-secondary)", testid ("camera-model-" ++ cam.id) ]
                                [ text
                                    ((case connString "model" cam of
                                        "" ->
                                            "ONVIF"

                                        m ->
                                            m
                                     )
                                        ++ " · "
                                        ++ connString "host" cam
                                    )
                                ]
                            ]

                        else
                            []
                       )
                )
            , span
                [ A.title
                    (if online == Just 0 then
                        "Offline"

                     else
                        "Online"
                    )
                , style "width" "8px"
                , style "height" "8px"
                , style "border-radius" "50%"
                , style "background"
                    (if online == Just 0 then
                        "#ef4444"

                     else
                        "#22c55e"
                    )
                , style "display" "inline-block"
                ]
                []
            ]
         , if isIntelbras then
            viewOnvifPlayer model cam

           else if connBool "hasWebRtc" cam then
            viewNestPlayer model cam

           else
            div [ style "background" "#000", style "border-radius" "8px", style "aspect-ratio" "16/9", style "display" "flex", style "align-items" "center", style "justify-content" "center", style "color" "#64748b", style "font-size" "12px" ]
                [ text "Live view not supported for this camera" ]
         ]
            ++ (case lastEvent of
                    Just ev ->
                        [ div [ style "margin-top" "8px", style "font-size" "12px", style "color" "var(--text-secondary)" ]
                            [ text ("Last event: " ++ H.eventLabel ev ++ " · " ++ H.timeAgo (max shared.now model.now) ev.timestamp) ]
                        ]

                    Nothing ->
                        []
               )
            ++ (if isIntelbras then
                    [ Html.map CountersMsg (Counters.view shared cam.id (List.filter (\c -> c.deviceId == cam.id) model.counters) model.countersUi) ]

                else
                    []
               )
        )


wsPath : String -> String
wsPath id =
    "/api/cameras/go2rtc/api/ws?src=cam-" ++ id


playerMode : String
playerMode =
    "mse,hls,mjpeg"


viewOnvifPlayer : Model -> Device -> Html Msg
viewOnvifPlayer model cam =
    let
        p =
            onvifPlayer model cam.id
    in
    div
        [ testid ("onvif-live-player-" ++ cam.id)
        , attribute "data-mode" playerMode
        , attribute "data-src" (wsPath cam.id)
        , attribute "data-state"
            (if p.live then
                "live"

             else
                "idle"
            )
        , style "position" "relative"
        , style "background" "#000"
        , style "border-radius" "8px"
        , style "overflow" "hidden"
        , style "aspect-ratio" "16/9"
        ]
        (div
            [ style "position" "absolute"
            , style "inset" "0"
            , style "display"
                (if p.live then
                    "block"

                 else
                    "none"
                )
            ]
            (if p.live then
                [ node "nunsolar-go2rtc" [ attribute "src" (wsPath cam.id), attribute "mode" playerMode, style "display" "block", style "width" "100%", style "height" "100%" ] [] ]

             else
                []
            )
            :: (if p.live then
                    [ div [ style "position" "absolute", style "bottom" "8px", style "right" "8px", style "display" "flex", style "gap" "6px" ]
                        [ button [ class "dm-btn dm-btn-sm", onClick (OnvifStop cam.id), style "font-size" "12px", testid ("onvif-live-stop-" ++ cam.id) ] [ text "Stop" ] ]
                    ]

                else
                    (if p.posterOk then
                        [ img
                            [ testid ("onvif-live-poster-" ++ cam.id)
                            , src ("/api/cameras/" ++ cam.id ++ "/snapshot.jpg?t=" ++ String.fromInt p.posterTs)
                            , A.alt (cam.name ++ " snapshot")
                            , on "error" (D.succeed (PosterLoaded cam.id False))
                            , style "position" "absolute"
                            , style "inset" "0"
                            , style "width" "100%"
                            , style "height" "100%"
                            , style "object-fit" "cover"
                            , style "opacity" "0.85"
                            ]
                            []
                        ]

                     else
                        []
                    )
                        ++ [ div [ style "position" "absolute", style "inset" "0", style "display" "flex", style "flex-direction" "column", style "align-items" "center", style "justify-content" "center", style "gap" "8px", style "color" "#94a3b8" ]
                                (button [ testid ("onvif-live-play-" ++ cam.id), class "dm-btn dm-btn-primary", onClick (OnvifPlay cam.id), style "font-size" "14px", style "padding" "8px 20px" ] [ text "▶ Live view" ]
                                    :: (if p.posterOk then
                                            []

                                        else
                                            [ span [ style "font-size" "11px" ] [ text "No snapshot yet" ] ]
                                       )
                                )
                           ]
               )
        )


viewNestPlayer : Model -> Device -> Html Msg
viewNestPlayer model cam =
    let
        p =
            nestPlayer model cam.id

        streaming =
            p.state == "connecting" || p.state == "live"

        stateDecoder =
            D.map2 (NestState cam.id)
                (D.at [ "detail", "state" ] D.string)
                (D.oneOf [ D.at [ "detail", "error" ] D.string, D.succeed "" ])
    in
    div [ testid ("nest-live-player-" ++ cam.id), style "position" "relative", style "background" "#000", style "border-radius" "8px", style "overflow" "hidden", style "aspect-ratio" "16/9" ]
        ((if streaming then
            [ node "nunsolar-nest-stream"
                [ attribute "device-id" cam.id
                , attribute "muted"
                    (if p.muted then
                        "true"

                     else
                        "false"
                    )
                , on "neststate" stateDecoder
                , style "display"
                    (if p.state == "live" then
                        "block"

                     else
                        "none"
                    )
                , style "width" "100%"
                , style "height" "100%"
                ]
                []
            ]

          else
            [ video [ A.autoplay True, attribute "playsinline" "", style "display" "none" ] [] ]
         )
            ++ (if p.state /= "live" then
                    [ div [ style "position" "absolute", style "inset" "0", style "display" "flex", style "flex-direction" "column", style "align-items" "center", style "justify-content" "center", style "gap" "8px", style "color" "#94a3b8" ]
                        (if p.state == "connecting" then
                            [ span [ style "font-size" "13px" ] [ text ("Connecting to " ++ cam.name ++ "…") ] ]

                         else
                            button [ testid ("nest-live-play-" ++ cam.id), class "dm-btn dm-btn-primary", onClick (NestPlay cam.id), style "font-size" "14px", style "padding" "8px 20px" ] [ text "▶ Live view" ]
                                :: (if p.state == "error" then
                                        [ span [ style "font-size" "12px", style "color" "#ef4444" ] [ text p.error ] ]

                                    else
                                        []
                                   )
                        )
                    ]

                else
                    [ div [ style "position" "absolute", style "bottom" "8px", style "right" "8px", style "display" "flex", style "gap" "6px" ]
                        [ button [ class "dm-btn dm-btn-sm", onClick (NestMute cam.id), style "font-size" "12px" ]
                            [ text
                                (if p.muted then
                                    "🔇"

                                 else
                                    "🔊"
                                )
                            ]
                        , button [ class "dm-btn dm-btn-sm", onClick (NestStop cam.id), style "font-size" "12px" ] [ text "Stop" ]
                        ]
                    ]
               )
        )


mediaUrl : String -> String
mediaUrl id =
    "/api/cameras/events/" ++ id ++ "/media"


viewEvent : Shared -> Model -> (String -> String) -> CameraEvent -> Html Msg
viewEvent shared model deviceName ev =
    let
        hasMedia =
            ev.mediaPath /= Nothing

        isImage =
            hasMedia && (ev.mediaType |> Maybe.map (String.startsWith "image/") |> Maybe.withDefault False)
    in
    button
        [ testid ("camera-event-" ++ ev.id)
        , onClick
            (if hasMedia then
                Select (Just ev)

             else
                NoOp
            )
        , style "display" "flex"
        , style "align-items" "center"
        , style "gap" "10px"
        , style "padding" "8px 10px"
        , style "background" "var(--bg-primary)"
        , style "border" "1px solid var(--border)"
        , style "border-radius" "8px"
        , style "cursor"
            (if hasMedia then
                "pointer"

             else
                "default"
            )
        , style "text-align" "left"
        , style "color" "var(--text-primary)"
        ]
        ([ if isImage then
            img [ src (mediaUrl ev.id), A.alt "", attribute "loading" "lazy", style "width" "64px", style "height" "36px", style "object-fit" "cover", style "border-radius" "4px" ] []

           else
            span [ style "width" "64px", style "text-align" "center", style "font-size" "20px" ]
                [ text
                    (if ev.mediaType == Just "video/mp4" then
                        "🎬"

                     else
                        "👁"
                    )
                ]
         , div [ style "flex" "1" ]
            [ div [ style "font-size" "13px" ] [ text (H.eventLabel ev ++ " — " ++ deviceName ev.deviceId) ]
            , div [ style "font-size" "11px", style "color" "var(--text-secondary)" ] [ text (TimeFmt.dateTime shared.zone ev.timestamp ++ " · " ++ H.timeAgo (max shared.now model.now) ev.timestamp) ]
            ]
         ]
            ++ (if hasMedia then
                    [ span [ style "font-size" "11px", style "color" "var(--text-secondary)" ] [ text "view ▸" ] ]

                else
                    []
               )
        )


viewModal : Shared -> CameraEvent -> (String -> String) -> Html Msg
viewModal shared ev deviceName =
    div
        [ testid "camera-media-modal"
        , onClick (Select Nothing)
        , style "position" "fixed"
        , style "inset" "0"
        , style "background" "rgba(0,0,0,0.8)"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "z-index" "1000"
        , style "padding" "24px"
        ]
        [ div [ stopPropagationOn "click" (D.succeed ( NoOp, True )), style "max-width" "900px", style "width" "100%", style "max-height" "90vh", style "overflow-y" "auto" ]
            [ div [ style "color" "#fff", style "margin-bottom" "8px", style "font-size" "14px" ]
                [ text (H.eventLabel ev ++ " — " ++ deviceName ev.deviceId ++ " · " ++ TimeFmt.dateTime shared.zone ev.timestamp) ]
            , if ev.mediaType == Just "video/mp4" then
                video [ A.controls True, A.autoplay True, src (mediaUrl ev.id), style "width" "100%", style "max-height" "70vh", style "border-radius" "8px" ] []

              else
                img [ src (mediaUrl ev.id), A.alt "Camera event", style "width" "100%", style "max-height" "70vh", style "object-fit" "contain", style "border-radius" "8px" ] []
            , button [ class "dm-btn", onClick (Select Nothing), style "margin-top" "8px" ] [ text "Close" ]
            ]
        ]
