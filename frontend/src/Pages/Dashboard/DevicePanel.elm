module Pages.Dashboard.DevicePanel exposing (dialog, effectiveOverride, panel, sortRows)

{-| Every device as a tile with its status and one-tap switch (the original's
HomeDevicePanel), and the device dialog with all its actions and readings
(DeviceDialog / DeviceActionBar).
-}

import Api exposing (Device, Reading, Readings)
import Dict exposing (Dict)
import Html exposing (Html, button, div, img, span, text)
import Html.Attributes as HA exposing (class, style)
import Html.Events exposing (onClick, stopPropagationOn)
import Json.Decode as D
import Pages.Dashboard.Devices as Dev exposing (Status(..))
import Pages.Dashboard.Energy exposing (toFixed)
import Pages.Dashboard.Types exposing (Filter(..), Model, Msg(..))
import Set
import Shared exposing (testid)
import Time
import TimeFmt


reads : Readings -> String -> Dict String Reading
reads readings id =
    Dict.get id readings |> Maybe.withDefault Dict.empty


{-| The optimistic on/off until the device reports the same value back.
-}
effectiveOverride : Model -> Device -> Dict String Reading -> Maybe Bool
effectiveOverride model d r =
    case Dict.get d.id model.overrides of
        Just o ->
            case Dev.deviceToggle d.kind r |> Maybe.andThen .isOn of
                Just actual ->
                    if actual == o then
                        Nothing

                    else
                        Just o

                Nothing ->
                    Just o

        Nothing ->
            Nothing


rank : Status -> Int
rank s =
    case s of
        On ->
            0

        Idle ->
            1

        Off ->
            2

        NoData ->
            3


sortRows : Model -> Int -> Readings -> List Device -> List ( Device, Status )
sortRows model now readings devices =
    devices
        |> List.map
            (\d ->
                let
                    r =
                        reads readings d.id

                    ( status, _ ) =
                        Dev.deviceStatus d.kind r now (effectiveOverride model d r)

                    power =
                        if status == NoData then
                            0

                        else
                            Dev.devicePower r
                in
                ( ( rank status, -power, ( Dev.collationKey d.name, d.name ) ), ( d, status ) )
            )
        |> List.sortWith (\( a, _ ) ( b, _ ) -> compareKey a b)
        |> List.map Tuple.second


compareKey : ( Int, Float, ( String, String ) ) -> ( Int, Float, ( String, String ) ) -> Order
compareKey ( r1, p1, n1 ) ( r2, p2, n2 ) =
    case compare r1 r2 of
        EQ ->
            case compare p1 p2 of
                EQ ->
                    compare n1 n2

                o ->
                    o

        o ->
            o


ago : Int -> Int -> String
ago ts now =
    let
        minutes =
            round (toFloat (now - ts) / 60000)
    in
    if minutes < 60 then
        String.fromInt minutes ++ " min ago"

    else
        let
            h =
                round (toFloat minutes / 60)
        in
        if h < 48 then
            String.fromInt h ++ " h ago"

        else
            String.fromInt (round (toFloat h / 24)) ++ " d ago"


filterKey : Filter -> String
filterKey f =
    case f of
        FAll ->
            "all"

        FOn ->
            "on"

        FOff ->
            "off"

        FNoData ->
            "nodata"


matches : Filter -> Status -> Bool
matches f s =
    case f of
        FAll ->
            True

        FOn ->
            s == On

        FOff ->
            s == Off

        FNoData ->
            s == NoData


panel : Model -> Int -> Readings -> List Device -> Html Msg
panel model now readings devices =
    let
        rows =
            sortRows model now readings devices

        count f =
            List.length (List.filter (\( _, s ) -> matches f s) rows)

        visible =
            List.filter (\( _, s ) -> matches model.filter s) rows

        filterBtn f label =
            button
                [ HA.attribute "role" "tab"
                , HA.attribute "aria-selected"
                    (if model.filter == f then
                        "true"

                     else
                        "false"
                    )
                , testid ("home-devices-filter-" ++ filterKey f)
                , class
                    ("hdp-filter"
                        ++ (if model.filter == f then
                                " hdp-filter-active"

                            else
                                ""
                           )
                    )
                , onClick (SetFilter f)
                ]
                [ text (label ++ " "), span [ class "hdp-count" ] [ text (String.fromInt (count f)) ] ]
    in
    div [ class "hdp", testid "home-devices" ]
        [ div [ class "hdp-header" ]
            [ div [ class "hdp-title" ] [ text "Devices" ]
            , div [ class "hdp-filters", HA.attribute "role" "tablist" ]
                [ filterBtn FAll "All", filterBtn FOn "On", filterBtn FOff "Off", filterBtn FNoData "No data" ]
            ]
        , if List.isEmpty visible then
            div [ class "hdp-empty" ] [ text "No devices here." ]

          else
            div [ class "hdp-grid" ] (List.map (\( d, _ ) -> tile model now (reads readings d.id) d) visible)
        ]


tile : Model -> Int -> Dict String Reading -> Device -> Html Msg
tile model now r d =
    let
        override =
            effectiveOverride model d r

        ( status, statusText ) =
            Dev.deviceStatus d.kind r now override

        last =
            Dev.lastReport r

        st =
            Dev.statusName status
    in
    div
        [ class ("hdp-tile hdp-" ++ st)
        , testid ("home-device-" ++ d.id)
        , HA.attribute "data-status" st
        , HA.attribute "role" "button"
        , HA.tabindex 0
        , HA.title d.name
        , onClick (OpenPopup d.id)
        , Html.Events.on "keydown"
            (D.field "key" D.string
                |> D.andThen
                    (\k ->
                        if k == "Enter" then
                            D.succeed (OpenPopup d.id)

                        else
                            D.fail "other key"
                    )
            )
        ]
        ([ span [ class "hdp-icon" ] [ text (Dev.deviceIcon d.name d.kind) ]
         , div [ class "hdp-body" ]
            ([ div [ class "hdp-name" ] [ text d.name ]
             , div [ class "hdp-meta" ]
                [ span [ class ("hdp-dot hdp-dot-" ++ st) ] []
                , text
                    (if status == NoData then
                        if last /= 0 then
                            "No data · " ++ ago last now

                        else
                            "No data yet"

                     else
                        statusText
                    )
                ]
             ]
                ++ (case Dict.get d.id model.tileErrors of
                        Just e ->
                            [ div [ class "hdp-error", testid ("home-device-error-" ++ d.id) ] [ text e ] ]

                        Nothing ->
                            []
                   )
            )
         ]
            ++ switchButton model d r
        )


stop : msg -> Html.Attribute msg
stop m =
    stopPropagationOn "click" (D.succeed ( m, True ))


switchButton : Model -> Device -> Dict String Reading -> List (Html Msg)
switchButton model d r =
    case Dev.deviceToggle d.kind r of
        Nothing ->
            []

        Just toggle ->
            let
                on =
                    case effectiveOverride model d r of
                        Just o ->
                            o

                        Nothing ->
                            Maybe.withDefault False toggle.isOn
            in
            [ button
                [ class
                    ("hdp-switch"
                        ++ (if on then
                                " hdp-switch-on"

                            else
                                ""
                           )
                    )
                , testid ("device-switch-" ++ d.id)
                , HA.attribute "role" "switch"
                , HA.attribute "aria-checked"
                    (if on then
                        "true"

                     else
                        "false"
                    )
                , HA.attribute "aria-label"
                    ((if on then
                        "Turn off "

                      else
                        "Turn on "
                     )
                        ++ toggle.what
                        ++ " of "
                        ++ d.name
                    )
                , HA.disabled (isBusy model d.id)
                , stop (Toggle d.id (not on))
                , stopPropagationOn "keydown" (D.succeed ( NoOp, True ))
                , stopPropagationOn "pointerdown" (D.succeed ( NoOp, True ))
                ]
                [ span [ class "hdp-knob" ] [] ]
            ]


isBusy : Model -> String -> Bool
isBusy model id =
    Set.member id model.tileBusy



-- DIALOG


primaryUnit : String -> String
primaryUnit u =
    if u == "C" then
        "°C"

    else
        u


formatValue : Float -> String
formatValue x =
    if x == toFloat (round x) then
        String.fromInt (round x)

    else
        toFixed 1 x


dialog : Model -> Time.Zone -> Int -> Readings -> Device -> Html Msg
dialog model zone now readings device =
    let
        r =
            reads readings device.id

        override =
            effectiveOverride model device r

        ( _, statusText ) =
            Dev.deviceStatus device.kind r now override

        last =
            Dev.lastReport r

        metrics =
            Dict.toList r
                |> (if device.kind == "felicity_inverter" then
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
    in
    div [ class "efh-popup-overlay", testid "efh-popup-overlay", onClick ClosePopup ]
        [ div
            [ class "efh-popup dad"
            , testid "efh-popup"
            , HA.attribute "role" "dialog"
            , HA.attribute "aria-label" device.name
            , stopPropagationOn "click" (D.succeed ( NoOp, True ))
            ]
            ([ div [ class "efh-popup-header" ]
                [ div [ style "display" "flex", style "align-items" "center", style "gap" "10px", style "min-width" "0" ]
                    [ span [ style "font-size" "28px" ] [ text (Dev.deviceIcon device.name device.kind) ]
                    , div [ style "min-width" "0" ]
                        [ div [ style "font-size" "16px", style "font-weight" "700" ] [ text device.name ]
                        , div [ style "font-size" "12px", style "color" "var(--text-secondary)", testid "device-dialog-status" ]
                            [ text
                                (Dev.deviceTypeLabel device.kind
                                    ++ " · "
                                    ++ statusText
                                    ++ (if last /= 0 then
                                            " · " ++ TimeFmt.hhmm zone last

                                        else
                                            ""
                                       )
                                )
                            ]
                        ]
                    ]
                , button [ class "efh-popup-close", testid "efh-popup-close", HA.attribute "aria-label" "Close", onClick ClosePopup ] [ text "✕" ]
                ]
             , actionBar model device r
             ]
                ++ (if List.isEmpty metrics then
                        []

                    else
                        [ div [ class "efh-popup-metrics" ]
                            (List.map
                                (\( key, rd ) ->
                                    div [ class "efh-popup-metric-row" ]
                                        [ span [ class "efh-popup-metric-label", HA.attribute "data-metric" key ] [ text (Dev.prettyMetric key) ]
                                        , span [ class "efh-popup-metric-value" ]
                                            [ text
                                                (formatValue rd.value
                                                    ++ (case rd.unit of
                                                            Just u ->
                                                                if u /= "" then
                                                                    " " ++ primaryUnit u

                                                                else
                                                                    ""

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


actionBar : Model -> Device -> Dict String Reading -> Html Msg
actionBar model device r =
    let
        toggle =
            Dev.deviceToggle device.kind r

        isOn =
            case effectiveOverride model device r of
                Just o ->
                    Just o

                Nothing ->
                    toggle |> Maybe.andThen .isOn

        extra =
            Dev.deviceActions device.kind r

        camera =
            Dev.hasSnapshot device.kind

        busy =
            model.dialogBusy /= Nothing

        ok key =
            if model.dialogOk == Just key then
                [ span [ class "dab-ok" ] [ text " ✓" ] ]

            else
                []

        sending key label =
            if model.dialogBusy == Just key then
                "Sending…"

            else
                label

        whatSuffix t =
            if t.what /= "power" then
                " " ++ t.what

            else
                ""

        labelPrinter =
            device.kind == "label_printer"

        nothing =
            toggle == Nothing && List.isEmpty extra && not camera && not (Dev.hasSettingsPanel device.kind) && not labelPrinter

        snapshotUrl =
            "/api/cameras/" ++ device.id ++ "/snapshot.jpg?t=" ++ String.fromInt model.snapTs
    in
    div [ class "dab", testid ("device-actions-" ++ device.id) ]
        (List.concat
            [ case toggle of
                Just t ->
                    [ button
                        [ class
                            ("dab-power"
                                ++ (if isOn == Just True then
                                        " is-on"

                                    else
                                        ""
                                   )
                            )
                        , testid ("device-power-" ++ device.id)
                        , HA.disabled busy
                        , onClick (DialogToggle device.id (isOn /= Just True))
                        ]
                        (text
                            (sending "toggle"
                                (if isOn == Just True then
                                    "Turn off" ++ whatSuffix t

                                 else
                                    "Turn on" ++ whatSuffix t
                                )
                            )
                            :: ok "toggle"
                        )
                    ]

                Nothing ->
                    []
            , if List.isEmpty extra then
                []

              else
                [ div [ class "dab-row" ]
                    (List.map
                        (\a ->
                            button
                                [ class "dab-btn"
                                , testid ("device-action-" ++ a.key ++ "-" ++ device.id)
                                , HA.disabled busy
                                , onClick (DialogAction device.id a.key)
                                ]
                                (text (sending a.key a.label) :: ok a.key)
                        )
                        extra
                    )
                ]
            , case model.dialogError of
                Just e ->
                    [ div [ class "dab-error", HA.attribute "role" "alert", testid ("device-action-error-" ++ device.id) ] [ text e ] ]

                Nothing ->
                    []
            , if camera then
                [ div [ class "dab-camera" ]
                    [ img
                        [ class "dab-snapshot"
                        , testid ("device-snapshot-" ++ device.id)
                        , HA.src snapshotUrl
                        , HA.alt (device.name ++ " snapshot")
                        ]
                        []
                    , div [ class "dab-row" ]
                        ((if Dev.hasLiveStream device.kind then
                            [ button [ class "dab-btn", testid ("device-live-" ++ device.id), onClick ToggleLive ]
                                [ text
                                    (if model.live then
                                        "🖼 Snapshot"

                                     else
                                        "▶ Live"
                                    )
                                ]
                            ]

                          else
                            []
                         )
                            ++ (if model.live then
                                    []

                                else
                                    [ button [ class "dab-btn", onClick RefreshSnapshot ] [ text "↻ Refresh" ] ]
                               )
                        )
                    ]
                ]

              else
                []
            , if Dev.hasSettingsPanel device.kind then
                if model.showSettings then
                    [ div [ class "dab-settings" ]
                        [ div [ style "font-size" "13px", style "color" "var(--text-secondary)", style "margin-bottom" "8px" ]
                            [ text "Charge limits and load output are set on the Energy Flow page." ]
                        , button [ class "dab-btn", onClick (ShowSettings False) ] [ text "Close" ]
                        ]
                    ]

                else
                    [ button [ class "dab-btn", testid ("device-settings-" ++ device.id), onClick (ShowSettings True) ] [ text "⚙ Settings" ] ]

              else
                []
            , if nothing then
                [ div [ class "dab-none" ] [ text "Read-only device — no actions." ] ]

              else
                []
            ]
        )
