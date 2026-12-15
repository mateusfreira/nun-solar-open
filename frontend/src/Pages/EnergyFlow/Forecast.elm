module Pages.EnergyFlow.Forecast exposing (FlowModel, RateEta(..), Summary, batteryW, bmsRateLine, decoder, forecastCheck, rateEta)

{-| The main bank's forecast learned from its BMS (GET /api/energy-forecast, fitted
hourly by the server's `energy_forecast.rs`):

    battery W ≈ solarGain × solar − loadGain × load − idleW      (+ = charging)

capped near full by `taper`. Used by the 72 h timeline, the "at this rate" line
and the forecast check.

-}

import Html exposing (Html, li, p, text, ul)
import Html.Attributes exposing (attribute, class)
import Json.Decode as D
import Pages.EnergyFlow.Fmt as Fmt
import Shared exposing (testid)


type alias FlowModel =
    { kind : String, solarGain : Float, loadGain : Float, idleW : Float, hours : Float, taper : List ( Float, Float ), taperKind : String }


type alias Score =
    { n : Int, err : Maybe Float, bias : Maybe Float, wrong : Int }


type alias Summary =
    { bankDeviceId : Maybe String, model : FlowModel, horizons : List ( Int, Score ), full : Maybe Score, cutoff : Maybe Score, logged : Int }


decoder : D.Decoder Summary
decoder =
    let
        num name =
            D.oneOf [ D.field name D.float, D.succeed 0 ]

        score e b =
            D.map4 Score (D.field "n" D.int) (D.maybe (D.field e D.float)) (D.maybe (D.field b D.float)) (D.oneOf [ D.field "wrongCalls" D.int, D.succeed 0 ])

        acc name dec =
            D.maybe (D.at [ "accuracy", name ] dec)

        model =
            D.map7 FlowModel
                (D.field "kind" D.string)
                (num "solarGain")
                (num "loadGain")
                (num "idleW")
                (D.map2 (+) (num "dayHours") (num "nightHours"))
                (D.oneOf [ D.field "taper" (D.list (D.map2 Tuple.pair (D.field "socPct" D.float) (D.field "maxW" D.float))), D.succeed [] ])
                (D.oneOf [ D.field "taperKind" D.string, D.succeed "default" ])
    in
    D.map6 Summary
        (D.maybe (D.at [ "setup", "bankDeviceId" ] D.string))
        (D.field "model" model)
        (acc "horizons" (D.list (D.map2 Tuple.pair (D.field "h" D.int) (score "meanAbsErr" "bias"))) |> D.map (Maybe.withDefault []))
        (acc "full" (score "meanAbsErrH" "biasH"))
        (acc "cutoff" (score "meanAbsErrH" "biasH"))
        (acc "logged" D.int |> D.map (Maybe.withDefault 0))


{-| Most the bank takes at this % (no limit below the taper), linear between points.
-}
capW : List ( Float, Float ) -> Float -> Float
capW taper soc =
    case taper of
        ( s0, w0 ) :: rest ->
            if soc < s0 then
                1 / 0

            else
                case rest of
                    ( s1, w1 ) :: _ ->
                        if soc <= s1 then
                            w0 + (w1 - w0) * (soc - s0) / max 1.0e-9 (s1 - s0)

                        else
                            capW rest soc

                    [] ->
                        w0

        [] ->
            1 / 0


{-| What the main bank gains (+) or gives (−) at this %: the house load only
while above the cut-off (`alive`), charging capped near full.
-}
batteryW : FlowModel -> Float -> Bool -> Float -> Float -> Float
batteryW m socPct alive solar load =
    let
        w =
            m.solarGain * max 0 solar - (if alive then m.loadGain * max 0 load + m.idleW else 0)
    in
    if w > 0 then
        min w (capW m.taper socPct)

    else
        w


type RateEta
    = Charging Float (Maybe Float) Bool -- W, ms to full (none if the taper never lets it finish), slowed near full
    | Discharging Float Float -- W, ms to the cut-off
    | Idle Float


{-| "At this rate": the BMS's battery power held flat, charging slowed by the taper.
-}
rateEta : FlowModel -> Float -> Float -> Float -> Float -> RateEta
rateEta m capacityWh soc cutoffPct w =
    if w > 30 && soc < 100 then
        let
            caps =
                List.map (\i -> capW m.taper (soc + (100 - soc) * (toFloat i + 0.5) / 100)) (List.range 0 99)

            ms =
                List.sum (List.map (\c -> (100 - soc) * capacityWh / 10000 / min w c * 3600000) caps)
        in
        Charging w (if List.any (\c -> c <= 1) caps then Nothing else Just ms) (List.any (\c -> c < w) caps)

    else if w < -30 then
        Discharging w (max 0 (capacityWh * (soc - cutoffPct) / 100) / -w * 3600000)

    else
        Idle w


type alias T =
    String -> List ( String, String ) -> String


bmsRateLine : T -> RateEta -> Float -> Html msg
bmsRateLine t rate cutoffPct =
    let
        ( kind, key, args ) =
            case rate of
                Charging w (Just ms) slows ->
                    ( "charging", if slows then "chargingTaper" else "charging", [ ( "w", Fmt.watts w ), ( "d", Fmt.fmtDuration (round ms) ) ] )

                Charging w Nothing _ ->
                    ( "charging", "chargingNoFull", [ ( "w", Fmt.watts w ) ] )

                Discharging w ms ->
                    ( "discharging", "discharging", [ ( "w", Fmt.watts -w ), ( "d", Fmt.fmtDuration (round ms) ), ( "cut", Fmt.jsNum cutoffPct ) ] )

                Idle w ->
                    ( "idle", "idle", [ ( "w", Fmt.watts w ) ] )
    in
    p [ class "efs-muted efs-current", testid "efs-bms-rate", attribute "data-kind" kind ] [ text (t ("energyflow.rate." ++ key) args) ]


{-| How the forecast is made and how its past forecasts did against the BMS.
-}
forecastCheck : T -> Summary -> Html msg
forecastCheck t s =
    let
        ( m, k ) =
            ( s.model, \key -> t ("energyflow.check." ++ key) )

        int =
            String.fromInt

        ( pct, err ) =
            ( \x -> int (round (x * 100)), Maybe.map (Fmt.toFixed 1) >> Maybe.withDefault "–" )

        lean limit hi lo b =
            case b of
                Just x ->
                    if abs x < limit then [] else [ k (if x > 0 then hi else lo) [] ]

                Nothing ->
                    []

        line id txt extras =
            li [ testid ("efs-check-" ++ id) ] [ text (String.join " · " (txt :: extras)) ]

        event key =
            Maybe.map (\e -> line key (k key [ ( "e", err e.err ), ( "n", int e.n ) ]) (lean 0.25 "later" "earlier" e.bias ++ (if e.wrong > 0 then [ k "wrongCalls" [ ( "n", int e.wrong ) ] ] else [])))
                << Maybe.andThen (\e -> if e.n > 0 then Just e else Nothing)

        scored =
            List.filter (\( _, h ) -> h.n > 0) s.horizons

        model =
            k (if m.kind == "fitted" then "modelFitted" else "modelDefault") [ ( "h", int (round m.hours) ), ( "solar", pct m.solarGain ), ( "load", pct m.loadGain ), ( "idle", int (round m.idleW) ) ]
                ++ " "
                ++ k (if m.taperKind == "learned" then "taperLearned" else "taperDefault") [ ( "soc", List.head m.taper |> Maybe.map (Tuple.first >> Fmt.jsNum) |> Maybe.withDefault "95" ) ]
    in
    Html.div [ class "efs-check", testid "efs-forecast-check" ]
        [ p [ class "efs-muted", testid "efs-forecast-model", attribute "data-kind" m.kind ] [ text model ]
        , if List.isEmpty scored then
            p [ class "efs-muted", testid "efs-check-pending" ]
                [ text (if s.logged == 0 then k "none" [] else if s.logged == 1 then k "pendingOne" [ ( "n", "1" ) ] else k "pending" [ ( "n", int s.logged ) ]) ]

          else
            ul [ class "efs-check-list", testid "efs-check-list" ]
                (List.map (\( h, e ) -> line ("h" ++ int h) (k "horizon" [ ( "h", int h ), ( "e", err e.err ), ( "n", int e.n ) ]) (lean 1 "tooHigh" "tooLow" e.bias)) scored
                    ++ List.filterMap identity [ event "full" s.full, event "cutoff" s.cutoff ]
                )
        ]
