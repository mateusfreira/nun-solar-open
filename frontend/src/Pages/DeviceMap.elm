module Pages.DeviceMap exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Device Map — drag devices from the palette onto the cutaway-house scene and
place them where they physically live (port of planner/ScenePlanner.tsx).
Positions persist in localStorage; markers show an icon + live status, and
tapping one opens quick actions (on/off, lock/unlock). The pointer/drop
geometry lives in the central island (js/islands/central.js).
-}

import Api exposing (Device)
import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, a, aside, b, button, div, h1, i, img, span, text)
import Html.Attributes exposing (attribute, class, disabled, href, src, style, tabindex, target, title)
import Html.Events exposing (on, onClick, stopPropagationOn)
import Http
import Json.Decode as D
import Json.Encode as E
import Ports
import Process
import Shared exposing (Effect(..), Event, Shared, testid)
import Task
import TimeFmt
import Ui.CentralDevices as Dev exposing (Command, Reads)
import Ui.CentralFmt exposing (jsNum, toFixed)
import Ui.CentralMetricLabels as Labels


storageKey : String
storageKey =
    "nun-device-map-positions"


type alias Pos =
    { x : Float, y : Float }


type alias Model =
    { pos : Dict String Pos
    , openId : Maybe String
    , detailId : Maybe String
    , busy : Dict String String
    , error : Dict String String
    , okKey : Dict String String
    , switchOvr : Dict String Bool
    , snapTs : Int
    }


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        stored =
            Shared.storageGet storageKey shared
    in
    ( { pos = decodePos stored
      , openId = Nothing
      , detailId = Nothing
      , busy = Dict.empty
      , error = Dict.empty
      , okKey = Dict.empty
      , switchOvr = Dict.empty
      , snapTs = shared.now
      }
    , case stored of
        Just _ ->
            Cmd.none

        Nothing ->
            Ports.js (E.object [ ( "kind", E.string "central.storage.get" ), ( "keys", E.list E.string [ storageKey ] ) ])
    )


decodePos : Maybe String -> Dict String Pos
decodePos stored =
    stored
        |> Maybe.andThen (D.decodeString (D.dict (D.map2 Pos (D.field "x" D.float) (D.field "y" D.float))) >> Result.toMaybe)
        |> Maybe.withDefault Dict.empty


encodePos : Dict String Pos -> String
encodePos pos =
    E.encode 0 (E.dict identity (\p -> E.object [ ( "x", E.float p.x ), ( "y", E.float p.y ) ]) pos)


clampF : Float -> Float
clampF v =
    max 0.02 (min 0.98 v)


type Msg
    = FromJs D.Value
    | Persist (Dict String Pos)
    | PlaceByTap String
    | Remove String
    | ToggleOpen String
    | CloseOpen
    | ShowDetail String
    | CloseDetail
    | Run Device String (List Command) (Maybe String) (Maybe Bool)
    | Ran String String (Maybe Bool) (Result Http.Error ())
    | ClearOk String String
    | RefreshSnapshot
    | NoOp


persist : Dict String Pos -> Model -> ( Model, Cmd Msg, List Effect )
persist next model =
    ( { model | pos = next }, Cmd.none, [ StorageSet storageKey (Just (encodePos next)) ] )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        NoOp ->
            ( model, Cmd.none, [] )

        FromJs v ->
            case D.decodeValue (D.field "kind" D.string) v of
                Ok "central.storage" ->
                    case D.decodeValue (D.at [ "values", storageKey ] (D.nullable D.string)) v of
                        Ok stored ->
                            ( { model | pos = decodePos stored }, Cmd.none, [] )

                        Err _ ->
                            ( model, Cmd.none, [] )

                Ok "central.dmap.place" ->
                    case D.decodeValue (D.map4 (\id x y p -> ( id, Pos x y, p )) (D.field "id" D.string) (D.field "x" D.float) (D.field "y" D.float) (D.field "persist" D.bool)) v of
                        Ok ( id, p, True ) ->
                            persist (Dict.insert id p model.pos) model

                        Ok ( id, p, False ) ->
                            ( { model | pos = Dict.insert id p model.pos }, Cmd.none, [] )

                        Err _ ->
                            ( model, Cmd.none, [] )

                Ok "central.confirmed" ->
                    case D.decodeValue (D.map2 Tuple.pair (D.field "id" D.string) (D.field "ok" D.bool)) v of
                        Ok ( cid, True ) ->
                            case String.split "|" cid of
                                [ "dmap", devId, key ] ->
                                    case List.filter (\d -> d.id == devId) shared.devices |> List.head of
                                        Just dev ->
                                            let
                                                reads =
                                                    readsOf shared dev.id
                                            in
                                            case Dev.deviceActions dev.kind reads |> List.filter (\ac -> ac.key == key) |> List.head of
                                                Just ac ->
                                                    send dev.id key ac.commands Nothing model

                                                Nothing ->
                                                    ( model, Cmd.none, [] )

                                        Nothing ->
                                            ( model, Cmd.none, [] )

                                _ ->
                                    ( model, Cmd.none, [] )

                        _ ->
                            ( model, Cmd.none, [] )

                _ ->
                    ( model, Cmd.none, [] )

        Persist next ->
            persist next model

        PlaceByTap id ->
            let
                n =
                    Dict.size model.pos

                p =
                    { x = clampF (0.5 + toFloat (modBy 5 n - 2) * 0.12), y = clampF (0.42 + toFloat (modBy 4 (n // 5)) * 0.1) }

                ( m, c, e ) =
                    persist (Dict.insert id p model.pos) model
            in
            ( { m | openId = Nothing }, c, e )

        Remove id ->
            let
                ( m, c, e ) =
                    persist (Dict.remove id model.pos) model
            in
            ( { m | openId = Nothing }, c, e )

        ToggleOpen id ->
            ( { model
                | openId =
                    if model.openId == Just id then
                        Nothing

                    else
                        Just id
              }
            , Cmd.none
            , []
            )

        CloseOpen ->
            ( { model | openId = Nothing }, Cmd.none, [] )

        ShowDetail id ->
            ( { model | detailId = Just id }, Cmd.none, [] )

        CloseDetail ->
            ( { model | detailId = Nothing }, Cmd.none, [] )

        Run dev key cmds confirmText switchTo ->
            case confirmText of
                Just txt ->
                    ( model
                    , Ports.js (E.object [ ( "kind", E.string "central.confirm" ), ( "id", E.string ("dmap|" ++ dev.id ++ "|" ++ key) ), ( "text", E.string txt ) ])
                    , []
                    )

                Nothing ->
                    send dev.id key cmds switchTo model

        Ran devId key switchTo res ->
            case res of
                Ok _ ->
                    ( { model
                        | busy = Dict.remove devId model.busy
                        , okKey = Dict.insert devId key model.okKey
                        , switchOvr =
                            case switchTo of
                                Just s ->
                                    Dict.insert devId s model.switchOvr

                                Nothing ->
                                    model.switchOvr
                      }
                    , Process.sleep 2500 |> Task.perform (\_ -> ClearOk devId key)
                    , []
                    )

                Err e ->
                    ( { model | busy = Dict.remove devId model.busy, error = Dict.insert devId (Api.errorMessage e) model.error }, Cmd.none, [] )

        ClearOk devId key ->
            if Dict.get devId model.okKey == Just key then
                ( { model | okKey = Dict.remove devId model.okKey }, Cmd.none, [] )

            else
                ( model, Cmd.none, [] )

        RefreshSnapshot ->
            ( { model | snapTs = shared.now }, Cmd.none, [] )


send : String -> String -> List Command -> Maybe Bool -> Model -> ( Model, Cmd Msg, List Effect )
send devId key cmds switchTo model =
    ( { model | busy = Dict.insert devId key model.busy, error = Dict.remove devId model.error, okKey = Dict.remove devId model.okKey }
    , Api.sendJson "POST" ("/api/devices/" ++ devId ++ "/command") (Dev.encodeCommands cmds) (D.succeed ()) (Ran devId key switchTo)
    , []
    )


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    Sub.batch
        [ Ports.fromJs FromJs
        , case model.detailId of
            Just _ ->
                Browser.Events.onKeyDown
                    (D.field "key" D.string
                        |> D.map
                            (\k ->
                                if k == "Escape" then
                                    CloseDetail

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


readsOf : Shared -> String -> Reads
readsOf shared id =
    Dict.get id shared.readings |> Maybe.withDefault Dict.empty


pctStyle : Float -> String
pctStyle f =
    jsNum (f * 100) ++ "%"


view : Shared -> Model -> Html Msg
view shared model =
    let
        narrow =
            shared.width <= 640

        placed =
            List.filter (\d -> Dict.member d.id model.pos) shared.devices

        unplaced =
            List.filter (\d -> not (Dict.member d.id model.pos)) shared.devices

        openDev =
            model.openId |> Maybe.andThen (\id -> List.filter (\d -> d.id == id) shared.devices |> List.head)
    in
    div [ class "dmap" ]
        [ div [ class "dmap-head" ]
            [ div []
                [ div [ class "central-eyebrow mono" ] [ text "SISTEMINHA · DEVICE MAP" ]
                , h1 [ class "central-title" ] [ text "Device Map" ]
                , div [ class "central-subline" ]
                    [ text
                        ((if narrow then
                            "Tap a device below to add it, then drag it onto its spot."

                          else
                            "Drag devices onto their spot."
                         )
                            ++ " Tap a device for actions (on/off, lock). Saved on this device."
                        )
                    ]
                ]
            , if List.isEmpty placed then
                text ""

              else
                button [ class "dm-btn", onClick (Persist Dict.empty) ] [ text "Reset all" ]
            ]
        , div [ class "dmap-body" ]
            [ aside [ class "dmap-palette" ]
                ([ div [ class "dmap-palette-title" ]
                    [ text
                        ("DEVICES "
                            ++ (if List.isEmpty unplaced then
                                    ""

                                else
                                    "(" ++ String.fromInt (List.length unplaced) ++ ")"
                               )
                        )
                    ]
                 ]
                    ++ (if List.isEmpty unplaced then
                            [ div [ class "central-hint" ] [ text "All placed. Drag any marker to move it." ] ]

                        else
                            []
                       )
                    ++ List.map
                        (\d ->
                            div
                                ([ class "dmap-chip"
                                 , attribute "draggable" "true"
                                 , attribute "data-id" d.id
                                 , testid ("dmap-chip-" ++ d.id)
                                 , title "Drag onto the house"
                                 ]
                                    ++ (if narrow then
                                            [ attribute "role" "button", tabindex 0, onClick (PlaceByTap d.id) ]

                                        else
                                            []
                                       )
                                )
                                [ span [ class "dmap-chip-ic" ] [ text (Dev.deviceIcon d.name d.kind) ]
                                , span [ class "dmap-chip-name" ] [ text d.name ]
                                ]
                        )
                        unplaced
                )
            , div
                [ class "dmap-scene"
                , style "background-image" "url(/assets/house-cutaway.jpg)"
                , style "aspect-ratio" "1448 / 1086"
                , on "click"
                    (sameTarget
                        |> D.map
                            (\same ->
                                if same then
                                    CloseOpen

                                else
                                    NoOp
                            )
                    )
                ]
                (List.map (marker shared model) placed
                    ++ (case openDev of
                            Just dev ->
                                case Dict.get dev.id model.pos of
                                    Just p ->
                                        [ div
                                            [ class "dmap-pop"
                                            , style "left" (pctStyle p.x)
                                            , style "top" (pctStyle p.y)
                                            , stopPropagationOn "pointerdown" (D.succeed ( NoOp, True ))
                                            ]
                                            [ div [ class "dmap-pop-name" ] [ text (Dev.deviceIcon dev.name dev.kind ++ " " ++ dev.name) ]
                                            , actionBar shared model dev True
                                            , button [ class "dm-btn dm-btn-sm", testid ("dmap-details-" ++ dev.id), onClick (ShowDetail dev.id) ] [ text "Details…" ]
                                            ]
                                        ]

                                    Nothing ->
                                        []

                            Nothing ->
                                []
                       )
                    ++ (if List.isEmpty placed then
                            [ div [ class "dmap-empty" ]
                                [ text
                                    (if narrow then
                                        "Tap a device below to put it on the house"

                                     else
                                        "Drag devices from the left onto the house →"
                                    )
                                ]
                            ]

                        else
                            []
                       )
                )
            ]
        , case model.detailId |> Maybe.andThen (\id -> List.filter (\d -> d.id == id) shared.devices |> List.head) of
            Just d ->
                dialog shared model d

            Nothing ->
                text ""
        ]


{-| True when the click hit the scene itself (not a marker or the popover).
-}
sameTarget : D.Decoder Bool
sameTarget =
    D.map2 (\t c -> t == c)
        (D.at [ "target", "className" ] D.value |> D.map (E.encode 0))
        (D.at [ "currentTarget", "className" ] D.value |> D.map (E.encode 0))


marker : Shared -> Model -> Device -> Html Msg
marker shared model d =
    let
        p =
            Dict.get d.id model.pos |> Maybe.withDefault { x = 0.5, y = 0.5 }

        val =
            case Dict.get d.id shared.readings of
                Just r ->
                    (Dev.deviceStatus d.kind r shared.now Nothing).text

                Nothing ->
                    ""
    in
    div
        [ class
            ("dmap-marker"
                ++ (if model.openId == Just d.id then
                        " open"

                    else
                        ""
                   )
            )
        , attribute "data-id" d.id
        , style "left" (pctStyle p.x)
        , style "top" (pctStyle p.y)
        , onClick (ToggleOpen d.id)
        ]
        [ button [ class "dmap-marker-x", stopPropagationOn "click" (D.succeed ( Remove d.id, True )) ] [ text "×" ]
        , span [ class "dmap-marker-ic" ] [ text (Dev.deviceIcon d.name d.kind) ]
        , span [ class "dmap-marker-txt" ]
            (b [] [ text d.name ]
                :: (if val == "" then
                        []

                    else
                        [ i [] [ text val ] ]
                   )
            )
        ]


{-| Every action of a device (DeviceActionBar), compact in the popover.
-}
actionBar : Shared -> Model -> Device -> Bool -> Html Msg
actionBar shared model dev compact =
    let
        reads =
            readsOf shared dev.id

        toggle =
            Dev.deviceToggle dev.kind reads

        extra =
            Dev.deviceActions dev.kind reads

        isOn =
            case Dict.get dev.id model.switchOvr of
                Just o ->
                    Just o

                Nothing ->
                    toggle |> Maybe.andThen .isOn

        busy =
            Dict.get dev.id model.busy

        ok key =
            if Dict.get dev.id model.okKey == Just key then
                [ span [ class "dab-ok" ] [ text " ✓" ] ]

            else
                []

        camera =
            Dev.hasSnapshot dev.kind

        labelPrinter =
            dev.kind == "label_printer"

        settingsPanel =
            dev.kind == "ecoflow_delta" || dev.kind == "srne_controller"

        nothing =
            toggle == Nothing && List.isEmpty extra && not camera && not settingsPanel && not labelPrinter

        snapUrl ts =
            "/api/cameras/" ++ dev.id ++ "/snapshot.jpg?t=" ++ String.fromInt ts
    in
    div
        [ class
            ("dab"
                ++ (if compact then
                        " dab-compact"

                    else
                        ""
                   )
            )
        , testid ("device-actions-" ++ dev.id)
        ]
        ((case toggle of
            Just tg ->
                let
                    on =
                        isOn == Just True

                    what =
                        if tg.what /= "power" then
                            " " ++ tg.what

                        else
                            ""
                in
                [ button
                    [ class
                        ("dab-power"
                            ++ (if on then
                                    " is-on"

                                else
                                    ""
                               )
                        )
                    , testid ("device-power-" ++ dev.id)
                    , disabled (busy /= Nothing)
                    , onClick
                        (Run dev
                            "toggle"
                            (if on then
                                tg.off

                             else
                                tg.on
                            )
                            Nothing
                            (Just (not on))
                        )
                    ]
                    (text
                        (if busy == Just "toggle" then
                            "Sending…"

                         else if on then
                            "Turn off" ++ what

                         else
                            "Turn on" ++ what
                        )
                        :: ok "toggle"
                    )
                ]

            Nothing ->
                []
         )
            ++ (if List.isEmpty extra then
                    []

                else
                    [ div [ class "dab-row" ]
                        (List.map
                            (\ac ->
                                button
                                    [ class "dab-btn"
                                    , testid ("device-action-" ++ ac.key ++ "-" ++ dev.id)
                                    , disabled (busy /= Nothing)
                                    , onClick (Run dev ac.key ac.commands ac.confirm Nothing)
                                    ]
                                    (text
                                        (if busy == Just ac.key then
                                            "Sending…"

                                         else
                                            ac.label
                                        )
                                        :: ok ac.key
                                    )
                            )
                            extra
                        )
                    ]
               )
            ++ (case Dict.get dev.id model.error of
                    Just err ->
                        [ div [ class "dab-error", attribute "role" "alert", testid ("device-action-error-" ++ dev.id) ] [ text err ] ]

                    Nothing ->
                        []
               )
            ++ (if camera && not compact then
                    [ div [ class "dab-camera" ]
                        [ img [ class "dab-snapshot", testid ("device-snapshot-" ++ dev.id), src (snapUrl model.snapTs), attribute "alt" (dev.name ++ " snapshot") ] []
                        , div [ class "dab-row" ] [ button [ class "dab-btn", onClick RefreshSnapshot ] [ text "↻ Refresh" ] ]
                        ]
                    ]

                else if camera then
                    [ a [ class "dab-btn", href (snapUrl shared.now), target "_blank", attribute "rel" "noreferrer" ] [ text "📷 Snapshot" ] ]

                else
                    []
               )
            ++ (if labelPrinter then
                    [ div [ class "dab-row" ] [ a [ class "dab-btn", testid ("device-print-labels-" ++ dev.id), href "/labels" ] [ text "🏷️ Print labels" ] ] ]

                else
                    []
               )
            ++ (if nothing then
                    [ div [ class "dab-none" ] [ text "Read-only device — no actions." ] ]

                else
                    []
               )
        )


dialog : Shared -> Model -> Device -> Html Msg
dialog shared model dev =
    let
        r =
            readsOf shared dev.id

        status =
            Dev.deviceStatus dev.kind r shared.now (Dict.get dev.id model.switchOvr)

        last =
            Dev.lastReport r

        metrics =
            Dict.toList r
                |> (if dev.kind == "felicity_inverter" then
                        List.sortBy
                            (\( k, _ ) ->
                                ( if String.contains "temperature" k then
                                    0

                                  else
                                    1
                                , k
                                )
                            )

                    else
                        identity
                   )

        unit u =
            case u of
                "W" ->
                    "W"

                "C" ->
                    "°C"

                _ ->
                    u
    in
    div [ class "efh-popup-overlay", testid "efh-popup-overlay", onClick CloseDetail ]
        [ div [ class "efh-popup dad", testid "efh-popup", attribute "role" "dialog", attribute "aria-label" dev.name, stopPropagationOn "click" (D.succeed ( NoOp, True )) ]
            ([ div [ class "efh-popup-header" ]
                [ div [ style "display" "flex", style "align-items" "center", style "gap" "10px", style "min-width" "0" ]
                    [ span [ style "font-size" "28px" ] [ text (Dev.deviceIcon dev.name dev.kind) ]
                    , div [ style "min-width" "0" ]
                        [ div [ style "font-size" "16px", style "font-weight" "700" ] [ text dev.name ]
                        , div [ style "font-size" "12px", style "color" "var(--text-secondary)", testid "device-dialog-status" ]
                            [ text
                                (Dev.deviceTypeLabel dev.kind
                                    ++ " · "
                                    ++ status.text
                                    ++ (if last > 0 then
                                            " · " ++ TimeFmt.hhmm shared.zone last

                                        else
                                            ""
                                       )
                                )
                            ]
                        ]
                    ]
                , button [ class "efh-popup-close", testid "efh-popup-close", attribute "aria-label" "Close", onClick CloseDetail ] [ text "✕" ]
                ]
             , actionBar shared model dev False
             ]
                ++ (if List.isEmpty metrics then
                        []

                    else
                        [ div [ class "efh-popup-metrics" ]
                            (List.map
                                (\( key, v ) ->
                                    div [ class "efh-popup-metric-row" ]
                                        [ span [ class "efh-popup-metric-label", attribute "data-metric" key ] [ text (Labels.prettyMetric key) ]
                                        , span [ class "efh-popup-metric-value" ]
                                            [ text
                                                ((if v.value == toFloat (round v.value) then
                                                    String.fromInt (round v.value)

                                                  else
                                                    toFixed 1 v.value
                                                 )
                                                    ++ (case v.unit of
                                                            Just u ->
                                                                if u == "" then
                                                                    ""

                                                                else
                                                                    " " ++ unit u

                                                            Nothing ->
                                                                ""
                                                       )
                                                )
                                            ]
                                        ]
                                )
                                metrics
                            )
                        ]
                   )
            )
        ]
