module Pages.EnergyFlow.BankDetail exposing (view, viewUnipower)

{-| Everything behind the 24 V row's "estimated from 2 of 5 batteries": the
estimate with its assumptions spelled out, each battery that can be read
(cells, limits, protection), and the ones that cannot. `viewUnipower` is the
same popup for a main bank read whole by a Unipower master battery's BMS.
-}

import Api exposing (Device, Readings)
import Dict
import Html exposing (Html, b, button, dd, div, dl, dt, i, label, li, p, section, small, span, text, ul)
import Html.Attributes exposing (attribute, class, style, title)
import Html.Events exposing (onClick, stopPropagationOn)
import Json.Decode as D
import Pages.EnergyFlow.BatteryBank as BatteryBank
import Pages.EnergyFlow.Fmt as Fmt
import Pages.EnergyFlow.Storage as Storage exposing (BankSoc)
import Shared exposing (Shared, testid)


type alias T =
    String -> List ( String, String ) -> String


flowWords : T -> Maybe Float -> Maybe String
flowWords t amps =
    amps
        |> Maybe.map
            (\a ->
                if abs a < 0.3 then
                    t "bank.resting" []

                else if a > 0 then
                    t "bank.charging" []

                else
                    t "bank.discharging" []
            )


factorStr : Float -> String
factorStr factor =
    if factor /= toFloat (truncate factor) then
        Fmt.toFixed 1 factor

    else
        Fmt.toFixed 0 factor


batteryCard : Shared -> Device -> Readings -> Int -> Maybe ( msg, Bool ) -> Html msg
batteryCard shared device latest now historyBtn =
    let
        t =
            Shared.tv shared

        r =
            Dict.get device.id latest |> Maybe.withDefault Dict.empty

        v m =
            Dict.get m r |> Maybe.map .value

        at =
            Dict.get "battery_voltage" r |> Maybe.map .timestamp

        fresh =
            case at of
                Just a ->
                    now - a <= Storage.bmsFreshMs

                Nothing ->
                    False

        cells =
            Dict.toList r
                |> List.filterMap
                    (\( k, rd ) ->
                        if String.startsWith "cell_voltage_" k then
                            String.dropLeft 13 k |> String.toInt |> Maybe.map (\n -> ( n, rd.value ))

                        else
                            Nothing
                    )
                |> List.sortBy Tuple.first

        lo =
            cells |> List.map Tuple.second |> List.minimum

        hi =
            cells |> List.map Tuple.second |> List.maximum

        flags =
            BatteryBank.protectionFlags (v "bms_protection_bits")

        chargeOn =
            v "bms_charge_fet"

        dischargeOn =
            v "bms_discharge_fet"

        amps =
            v "battery_current"

        tripped =
            not (List.isEmpty flags) || chargeOn == Just 0 || dischargeOn == Just 0
    in
    li
        [ class
            ("bd-battery "
                ++ (if fresh then
                        ""

                    else
                        "is-quiet"
                   )
                ++ " "
                ++ (if tripped then
                        "is-tripped"

                    else
                        ""
                   )
            )
        , testid "bank-battery"
        , attribute "data-device-id" device.id
        , attribute "data-fresh"
            (if fresh then
                "true"

             else
                "false"
            )
        ]
        (div [ class "bd-battery-head" ]
            [ b [ testid "bank-battery-name" ] [ text device.name ]
            , case ( historyBtn, Dict.get device.id latest ) of
                ( Just ( msg, on ), Just _ ) ->
                    button
                        [ class
                            ("bd-history-btn"
                                ++ (if on then
                                        " is-active"

                                    else
                                        ""
                                   )
                            )
                        , testid "bank-battery-history"
                        , attribute "aria-pressed"
                            (if on then
                                "true"

                             else
                                "false"
                            )
                        , title (Shared.t shared "history.show")
                        , onClick msg
                        ]
                        [ text "📈" ]

                _ ->
                    text ""
            , small
                [ class
                    (if fresh then
                        ""

                     else
                        "bd-warn"
                    )
                , testid "bank-battery-age"
                ]
                [ text
                    (case at of
                        Nothing ->
                            t "bank.neverRead" []

                        Just a ->
                            if fresh then
                                t "bank.lastRead" [ ( "ago", Fmt.fmtAgo (now - a) ) ]

                            else
                                t "bank.notAnswering" [ ( "ago", Fmt.fmtAgo (now - a) ) ]
                    )
                ]
            ]
            :: (if at == Nothing then
                    []

                else
                    [ div [ class "bd-nums" ]
                        ([ span [] [ b [ testid "bank-battery-soc" ] [ text (v "battery_soc" |> Maybe.map (\s -> String.fromInt (round s) ++ "%") |> Maybe.withDefault "—") ] ]
                         , span [ testid "bank-battery-voltage" ] [ text (v "battery_voltage" |> Maybe.map (\x -> Fmt.toFixed 2 x ++ " V") |> Maybe.withDefault "—") ]
                         , span [ testid "bank-battery-current" ]
                            [ text ((amps |> Maybe.map (\a -> Fmt.signed 1 a ++ " A") |> Maybe.withDefault "—") ++ " ")
                            , i [] [ text (flowWords t amps |> Maybe.withDefault "") ]
                            ]
                         ]
                            ++ (case v "battery_temperature" of
                                    Just temp ->
                                        [ span [] [ text (Fmt.toFixed 1 temp ++ " °C") ] ]

                                    Nothing ->
                                        []
                               )
                        )
                    , div [ class "bd-sub" ]
                        (List.filterMap identity
                            [ v "battery_remaining_ah"
                                |> Maybe.map
                                    (\ah ->
                                        let
                                            full =
                                                case v "battery_full_capacity_ah" of
                                                    Just x ->
                                                        x

                                                    Nothing ->
                                                        Maybe.withDefault 0 (v "battery_capacity_ah")
                                        in
                                        span [] [ text (t "bank.remaining" [ ( "ah", Fmt.toFixed 1 ah ), ( "full", Fmt.toFixed 0 full ) ]) ]
                                    )
                            , v "battery_cycles" |> Maybe.map (\c -> span [] [ text (t "bank.cycles" [ ( "n", String.fromInt (round c) ) ]) ])
                            ]
                        )
                    ]
                        ++ (if List.isEmpty cells then
                                []

                            else
                                [ div [ class "bd-cells", testid "bank-battery-cells" ]
                                    (List.map
                                        (\( n, volts ) ->
                                            let
                                                mark =
                                                    if hi /= lo && Just volts == lo then
                                                        "low"

                                                    else if hi /= lo && Just volts == hi then
                                                        "high"

                                                    else
                                                        ""
                                            in
                                            span
                                                ([ class
                                                    ("bd-cell "
                                                        ++ (if mark /= "" then
                                                                "is-" ++ mark

                                                            else
                                                                ""
                                                           )
                                                    )
                                                 , testid "bank-cell"
                                                 , attribute "data-mark" mark
                                                 ]
                                                    ++ (if mark == "low" then
                                                            [ title (t "bank.weakest" []) ]

                                                        else if mark == "high" then
                                                            [ title (t "bank.strongest" []) ]

                                                        else
                                                            []
                                                       )
                                                )
                                                [ i [] [ text (String.fromInt n) ], text (Fmt.toFixed 3 volts ++ " V") ]
                                        )
                                        cells
                                        ++ (case v "cell_voltage_delta" of
                                                Just d ->
                                                    [ small [ testid "bank-battery-spread" ] [ text (t "bank.spread" [ ( "mv", String.fromInt (round d) ) ]) ] ]

                                                Nothing ->
                                                    []
                                           )
                                    )
                                ]
                           )
                        ++ [ div [ class "bd-chips" ]
                                (List.filterMap identity
                                    [ chargeOn
                                        |> Maybe.map
                                            (\c ->
                                                span
                                                    [ class
                                                        (if c /= 0 then
                                                            "bd-chip is-ok"

                                                         else
                                                            "bd-chip is-bad"
                                                        )
                                                    , testid "bank-battery-charge"
                                                    ]
                                                    [ text
                                                        (if c /= 0 then
                                                            t "bank.chargeOn" []

                                                         else
                                                            t "bank.chargeOff" []
                                                        )
                                                    ]
                                            )
                                    , dischargeOn
                                        |> Maybe.map
                                            (\c ->
                                                span
                                                    [ class
                                                        (if c /= 0 then
                                                            "bd-chip is-ok"

                                                         else
                                                            "bd-chip is-bad"
                                                        )
                                                    , testid "bank-battery-discharge"
                                                    ]
                                                    [ text
                                                        (if c /= 0 then
                                                            t "bank.dischargeOn" []

                                                         else
                                                            t "bank.dischargeOff" []
                                                        )
                                                    ]
                                            )
                                    , if Maybe.withDefault 0 (v "bms_balancing_bits") /= 0 then
                                        Just (span [ class "bd-chip" ] [ text (t "bank.balancing" []) ])

                                      else
                                        Nothing
                                    ]
                                )
                           ]
                        ++ (if List.isEmpty flags then
                                []

                            else
                                [ p [ class "bd-protection", attribute "role" "alert", testid "bank-battery-protection" ]
                                    [ text
                                        (t "bank.protection"
                                            [ ( "flags"
                                              , flags
                                                    |> List.map
                                                        (\( key, lbl ) ->
                                                            let
                                                                k =
                                                                    "bms.protection." ++ key

                                                                tx =
                                                                    t k []
                                                            in
                                                            if tx == k then
                                                                lbl

                                                            else
                                                                tx
                                                        )
                                                    |> String.join ", "
                                              )
                                            ]
                                        )
                                    ]
                                ]
                           )
               )
        )


view :
    Shared
    ->
        { bank : Device
        , devices : List Device
        , latest : Readings
        , bms : Maybe BankSoc
        , controllerId : Maybe String
        , now : Int
        , onClose : msg
        , noOp : msg
        , history : Html msg
        , historyId : String
        , onHistory : String -> msg
        , onHistoryBack : msg
        }
    -> Html msg
view shared cfgIn =
    case BatteryBank.readConfig cfgIn.bank.metadata of
        Nothing ->
            text ""

        Just cfg ->
            let
                t =
                    Shared.tv shared

                now =
                    cfgIn.now

                cov =
                    BatteryBank.coverage cfg

                r =
                    Dict.get cfgIn.bank.id cfgIn.latest |> Maybe.withDefault Dict.empty

                v m =
                    Dict.get m r |> Maybe.map .value

                usable =
                    case cfgIn.bms of
                        Just bms ->
                            bms.state /= Storage.Silent

                        Nothing ->
                            False

                factor =
                    if cov.monitoredAh > 0 then
                        cov.totalAh / cov.monitoredAh

                    else
                        1

                controllerV =
                    cfgIn.controllerId |> Maybe.andThen (\cid -> Api.metric cid "battery_voltage" cfgIn.latest)

                controllerFresh =
                    case controllerV of
                        Just cv ->
                            now - cv.timestamp <= 15 * 60000

                        Nothing ->
                            False

                bankV =
                    v "battery_voltage"

                amps =
                    v "battery_current"

                headline =
                    case cfgIn.bms of
                        Just bms ->
                            case bms.updatedAt of
                                Nothing ->
                                    t "bank.never" []

                                Just upd ->
                                    if usable then
                                        t "bank.from" [ ( "n", String.fromInt bms.reporting ), ( "total", String.fromInt bms.total ) ] ++ " · " ++ t "bank.updated" [ ( "ago", Fmt.fmtAgo (now - upd) ) ]

                                    else
                                        t "bank.silent" [ ( "ago", Fmt.fmtAgo (now - upd) ) ]

                        Nothing ->
                            t "bank.never" []
            in
            div [ class "efh-popup-overlay", testid "bank-detail-overlay", onClick cfgIn.onClose ]
                [ div
                    [ class "efh-popup bd"
                    , testid "bank-detail"
                    , attribute "role" "dialog"
                    , attribute "aria-label" cfgIn.bank.name
                    , stopPropagationOn "click" (D.succeed ( cfgIn.noOp, True ))
                    ]
                    ([ div [ class "efh-popup-header" ]
                        [ div [ style "min-width" "0" ]
                            [ div [ style "font-size" "16px", style "font-weight" "700" ] [ text ("🔋 " ++ cfgIn.bank.name) ]
                            , div [ class "bd-headline", testid "bank-detail-source" ] [ text headline ]
                            ]
                        , button [ class "efh-popup-close", testid "bank-detail-close", attribute "aria-label" (t "bank.close" []), onClick cfgIn.onClose ] [ text "✕" ]
                        ]
                     ]
                        ++ (if usable then
                                [ section [ class "bd-estimate", testid "bank-estimate" ]
                                    ([ div [ class "bd-big" ]
                                        ([ b [ testid "bank-estimate-soc" ] [ text ("≈ " ++ String.fromInt (round (cfgIn.bms |> Maybe.andThen .socPct |> Maybe.withDefault 0)) ++ "%") ] ]
                                            ++ (case v "battery_remaining_ah" of
                                                    Just ah ->
                                                        [ small [ testid "bank-estimate-ah" ] [ text (t "bank.ofAh" [ ( "ah", Fmt.toFixed 0 ah ), ( "total", Fmt.jsNum cov.totalAh ) ]) ] ]

                                                    Nothing ->
                                                        []
                                               )
                                        )
                                     , dl [ class "bd-grid" ]
                                        ([ div []
                                            [ dt [] [ text (t "bank.voltage" []) ]
                                            , dd [ testid "bank-estimate-voltage" ] [ text (bankV |> Maybe.map (\x -> Fmt.toFixed 2 x ++ " V") |> Maybe.withDefault "—") ]
                                            , small []
                                                [ text
                                                    (if bankV /= Nothing then
                                                        t "bank.measured" []

                                                     else
                                                        t "bank.voltageUnknown" []
                                                    )
                                                ]
                                            ]
                                         , div []
                                            [ dt [] [ text (t "bank.current" []) ]
                                            , dd [ testid "bank-estimate-current" ] [ text (amps |> Maybe.map (\a -> "≈ " ++ Fmt.signed 1 a ++ " A") |> Maybe.withDefault "—") ]
                                            , small []
                                                [ text
                                                    ([ flowWords t amps
                                                     , v "branch_current" |> Maybe.map (\bc -> t "bank.scaled" [ ( "a", Fmt.signed 1 bc ), ( "factor", factorStr factor ) ])
                                                     ]
                                                        |> List.filterMap identity
                                                        |> String.join " · "
                                                    )
                                                ]
                                            ]
                                         ]
                                            ++ (case v "battery_power" of
                                                    Just pw ->
                                                        [ div []
                                                            [ dt [] [ text (t "bank.power" []) ]
                                                            , dd [ testid "bank-estimate-power" ] [ text ("≈ " ++ Fmt.signed 0 pw ++ " W") ]
                                                            ]
                                                        ]

                                                    Nothing ->
                                                        []
                                               )
                                        )
                                     ]
                                        ++ (case ( controllerFresh, controllerV, bankV ) of
                                                ( True, Just cv, Just bv ) ->
                                                    [ p
                                                        [ class
                                                            (if abs (cv.value - bv) > 0.5 then
                                                                "bd-check bd-warn"

                                                             else
                                                                "bd-check "
                                                            )
                                                        , testid "bank-controller-check"
                                                        ]
                                                        [ text (t "bank.controllerCheck" [ ( "v", Fmt.toFixed 1 cv.value ), ( "diff", Fmt.toFixed 2 (abs (cv.value - bv)) ) ]) ]
                                                    ]

                                                _ ->
                                                    []
                                           )
                                        ++ (case v "series_voltage_delta" of
                                                Just sv ->
                                                    [ p [ class "bd-check", testid "bank-series-delta" ]
                                                        [ text
                                                            (t "bank.seriesDelta"
                                                                [ ( "v", Fmt.toFixed 2 sv )
                                                                , ( "a", Fmt.toFixed 2 (Maybe.withDefault 0 (v "series_current_delta")) )
                                                                , ( "soc", Fmt.toFixed 0 (Maybe.withDefault 0 (v "series_soc_delta")) )
                                                                ]
                                                            )
                                                        ]
                                                    ]

                                                Nothing ->
                                                    []
                                           )
                                        ++ [ p [ class "bd-assumptions", testid "bank-assumptions" ]
                                                [ text
                                                    (t "bank.assumptions"
                                                        [ ( "n", String.fromInt cov.monitored )
                                                        , ( "total", String.fromInt cov.batteries )
                                                        , ( "factor", factorStr factor )
                                                        , ( "totalAh", Fmt.jsNum cov.totalAh )
                                                        , ( "monitoredAh", Fmt.jsNum cov.monitoredAh )
                                                        ]
                                                    )
                                                ]
                                           ]
                                    )
                                ]

                            else
                                []
                           )
                        ++ (if cfgIn.historyId /= cfgIn.bank.id then
                                [ p [ class "bd-history-of", testid "bank-history-of" ]
                                    [ text (cfgIn.devices |> List.filter (\d -> d.id == cfgIn.historyId) |> List.head |> Maybe.map .name |> Maybe.withDefault "")
                                    , button [ onClick cfgIn.onHistoryBack, testid "bank-history-back" ] [ text (Shared.t shared "history.backToBank") ]
                                    ]
                                ]

                            else
                                []
                           )
                        ++ [ div [ class "bd-history" ] [ cfgIn.history ] ]
                        ++ [ section [ class "bd-layout", testid "bank-layout" ]
                                (List.indexedMap
                                    (\bi branch ->
                                        div [ class "bd-branch", testid "bank-branch" ]
                                            [ label [] [ text (branch.label |> Maybe.withDefault (t "bank.string" [ ( "n", String.fromInt (bi + 1) ) ])) ]
                                            , ul []
                                                (List.map
                                                    (\member ->
                                                        case member.deviceId |> Maybe.andThen (\id -> List.filter (\d -> d.id == id) cfgIn.devices |> List.head) of
                                                            Just device ->
                                                                batteryCard shared device cfgIn.latest now (Just ( cfgIn.onHistory device.id, cfgIn.historyId == device.id ))

                                                            Nothing ->
                                                                li [ class "bd-battery is-unread", testid "bank-battery-unread" ]
                                                                    [ div [ class "bd-battery-head" ]
                                                                        [ b [] [ text (member.label |> Maybe.withDefault (t "bank.ah" [ ( "ah", Fmt.jsNum member.ah ) ])) ]
                                                                        , small []
                                                                            [ text
                                                                                (if member.deviceId /= Nothing then
                                                                                    t "bank.deviceGone" []

                                                                                 else
                                                                                    t "bank.noBluetooth" []
                                                                                )
                                                                            ]
                                                                        ]
                                                                    ]
                                                    )
                                                    branch.series
                                                )
                                            ]
                                    )
                                    cfg.branches
                                )
                           ]
                    )
                ]


{-| The main bank when a `unipower_bms` device gives its %: everything the
master pack reports over RS485, the whole bank measured by its own BMS (no
estimate), plus the limits the BMS sets.
-}
viewUnipower :
    Shared
    ->
        { bank : Device
        , latest : Readings
        , bms : Maybe BankSoc
        , now : Int
        , onClose : msg
        , noOp : msg
        }
    -> Html msg
viewUnipower shared cfgIn =
    let
        t =
            Shared.tv shared

        now =
            cfgIn.now

        r =
            Dict.get cfgIn.bank.id cfgIn.latest

        v m =
            r |> Maybe.andThen (Dict.get m) |> Maybe.map .value

        usable =
            case cfgIn.bms of
                Just bms ->
                    bms.state /= Storage.Silent && bms.socPct /= Nothing

                Nothing ->
                    False

        amps =
            v "battery_current"

        packs =
            v "bms_pack_count"

        headline =
            case cfgIn.bms |> Maybe.andThen .updatedAt of
                Nothing ->
                    t "unipower.never" []

                Just upd ->
                    if usable then
                        t "unipower.from" [ ( "n", String.fromInt (round (Maybe.withDefault 0 packs)) ) ] ++ " · " ++ t "bank.updated" [ ( "ago", Fmt.fmtAgo (now - upd) ) ]

                    else
                        t "unipower.silent" [ ( "ago", Fmt.fmtAgo (now - upd) ) ]

        item tid label value =
            div []
                [ dt [] [ text label ]
                , dd [ testid tid ] [ text (Maybe.withDefault "—" value) ]
                ]

        fixed d unit =
            Maybe.map (\x -> Fmt.toFixed d x ++ unit)
    in
    div [ class "efh-popup-overlay", testid "bank-detail-overlay", onClick cfgIn.onClose ]
        [ div
            [ class "efh-popup bd"
            , testid "bank-detail"
            , attribute "role" "dialog"
            , attribute "aria-label" cfgIn.bank.name
            , stopPropagationOn "click" (D.succeed ( cfgIn.noOp, True ))
            ]
            ([ div [ class "efh-popup-header" ]
                [ div [ style "min-width" "0" ]
                    [ div [ style "font-size" "16px", style "font-weight" "700" ] [ text ("🔋 " ++ cfgIn.bank.name) ]
                    , div [ class "bd-headline", testid "bank-detail-source" ] [ text headline ]
                    ]
                , button [ class "efh-popup-close", testid "bank-detail-close", attribute "aria-label" (t "bank.close" []), onClick cfgIn.onClose ] [ text "✕" ]
                ]
             ]
                ++ (if usable then
                        [ section [ class "bd-estimate", testid "bank-estimate" ]
                            [ div [ class "bd-big" ]
                                ([ b [ testid "bank-estimate-soc" ] [ text (String.fromInt (round (cfgIn.bms |> Maybe.andThen .socPct |> Maybe.withDefault 0)) ++ "%") ] ]
                                    ++ (case ( v "battery_remaining_ah", v "battery_capacity_ah" ) of
                                            ( Just ah, Just cap ) ->
                                                [ small [ testid "unipower-remaining-ah" ] [ text (t "unipower.ofAh" [ ( "ah", Fmt.toFixed 0 ah ), ( "total", Fmt.toFixed 0 cap ) ]) ] ]

                                            _ ->
                                                []
                                       )
                                )
                            , dl [ class "bd-grid" ]
                                [ item "bank-estimate-voltage" (t "bank.voltage" []) (fixed 2 " V" (v "battery_voltage"))
                                , div []
                                    [ dt [] [ text (t "bank.current" []) ]
                                    , dd [ testid "bank-estimate-current" ] [ text (amps |> Maybe.map (\a -> Fmt.signed 1 a ++ " A") |> Maybe.withDefault "—") ]
                                    , small [] [ text (flowWords t amps |> Maybe.withDefault "") ]
                                    ]
                                , item "bank-estimate-power" (t "bank.power" []) (v "battery_power" |> Maybe.map (\pw -> Fmt.signed 0 pw ++ " W"))
                                ]
                            ]
                        ]

                    else
                        []
                   )
                ++ (if r /= Nothing then
                        [ section [ class "bd-estimate", testid "unipower-detail" ]
                            [ dl [ class "bd-grid" ]
                                [ item "unipower-temperature" (t "unipower.temperature" []) (fixed 1 " °C" (v "battery_temperature"))
                                , item "unipower-soh" (t "unipower.soh" []) (v "battery_soh" |> Maybe.map (\x -> String.fromInt (round x) ++ "%"))
                                , item "unipower-pack-count"
                                    (t "unipower.packs" [])
                                    (packs |> Maybe.map (\n -> t "unipower.packsValue" [ ( "n", String.fromInt (round n) ), ( "ah", String.fromInt (round n * 100) ) ]))
                                , item "unipower-charge-voltage" (t "unipower.chargeVoltage" []) (fixed 2 " V" (v "bms_charge_voltage"))
                                , item "unipower-cutoff-voltage" (t "unipower.cutoffVoltage" []) (fixed 2 " V" (v "bms_low_voltage_cutoff"))
                                , item "unipower-charge-limit" (t "unipower.chargeLimit" []) (fixed 0 " A" (v "bms_charge_current_limit"))
                                ]
                            , p [ class "bd-assumptions", testid "unipower-note" ] [ text (t "unipower.note" []) ]
                            ]
                        ]

                    else
                        []
                   )
            )
        ]
