module Pages.EnergyFlow.Controls exposing
    ( Kind(..)
    , Model
    , Msg
    , init
    , kindName
    , subscriptions
    , update
    , view
    , viewWith
    )

{-| Quick-control popover for the SRNE (health, restart, load output, battery
protection settings), the EcoFlow (charging and output settings) and the
Felicity (its live numbers plus the on/off of the smart plug that feeds the
24 V charger from its AC output, "Felicity Sistema 24v"). The EcoFlow AC
output is deliberately not offered: it powers the network.
-}

import Api
import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, b, button, details, div, header, i, input, label, li, ol, output, p, section, span, strong, summary, text, ul)
import Html.Attributes exposing (attribute, class, disabled, step, style, tabindex, type_, value)
import Html.Events exposing (on, onClick, onInput)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.EnergyFlow.Fmt as Fmt
import Pages.EnergyFlow.Srne as Srne
import Ports
import Process
import Shared exposing (Shared, testid)
import Task


type Kind
    = SrneKind
    | EcoKind
    | FelicityKind


kindName : Kind -> String
kindName k =
    case k of
        SrneKind ->
            "srne"

        EcoKind ->
            "eco"

        FelicityKind ->
            "felicity"


type alias HealthView =
    { health : Srne.Health, since : Maybe Int }


type SysSetting
    = Auto
    | Fixed Float


type alias SrneSettings =
    { systemVoltageSetting : SysSetting
    , systemVoltageDetected : Float
    , volts : Dict String Float
    , overDischargeDelayS : Float
    }


type alias Recommended =
    { systemVoltage : Float, volts : Dict String Float, overDischargeDelayS : Float }


type alias CState =
    { load : Maybe Bool
    , health : Maybe HealthView
    , settings : Maybe SrneSettings
    , settingsAt : Maybe Int
    , recommended : Maybe Recommended
    , backupReserveSoc : Maybe Float
    , acChargeWatts : Maybe Float
    , maxChargeSoc : Maybe Float
    , minDischargeSoc : Maybe Float
    , carPort : Maybe Bool
    , usb : Maybe Bool
    , switch : Maybe Bool
    , powerW : Maybe Float
    , name : Maybe String
    }


{-| The Felicity popover without a 24 V plug: nothing to load, only the inverter's numbers. -}
emptyState : CState
emptyState =
    CState Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing


type StatusState
    = Busy
    | Done
    | Failed String


type RestartPhase
    = RIdle
    | RSending
    | RWaiting
    | ROk
    | RStill
    | RError String


type SavePhase
    = SIdle
    | SSaving
    | SOk String
    | SError String


type Pending
    = PendingSend String String E.Value (CState -> CState)
    | PendingRestart
    | PendingSave Bool


type alias Model =
    { kind : Kind
    , deviceId : String
    , inline : Bool
    , state : Maybe CState
    , before : Maybe CState
    , loadError : Maybe String
    , status : Maybe ( String, StatusState )
    , restart : RestartPhase
    , restartUntil : Int
    , draft : Maybe (Dict String String)
    , dirty : Bool
    , lock24 : Bool
    , save : SavePhase
    , sliders : Dict String Float
    , pending : Maybe Pending
    , seq : Int
    }


{-| For `FelicityKind` the device is the 24 V smart plug; "" when there is none. -}
init : Kind -> String -> Bool -> ( Model, Cmd Msg )
init kind deviceId inline =
    let
        noPlug =
            kind == FelicityKind && deviceId == ""
    in
    ( { kind = kind
      , deviceId = deviceId
      , inline = inline
      , state =
            if noPlug then
                Just emptyState

            else
                Nothing
      , before = Nothing
      , loadError = Nothing
      , status = Nothing
      , restart = RIdle
      , restartUntil = 0
      , draft = Nothing
      , dirty = False
      , lock24 = False
      , save = SIdle
      , sliders = Dict.empty
      , pending = Nothing
      , seq = 0
      }
    , if noPlug then
        Cmd.none

      else
        load deviceId Loaded
    )


load : String -> (Result Http.Error CState -> msg) -> Cmd msg
load deviceId toMsg =
    Api.getJson ("/api/devices/" ++ deviceId ++ "/controls") stateDecoder toMsg



-- Decoders


opt : String -> D.Decoder a -> D.Decoder (Maybe a)
opt name dec =
    D.oneOf [ D.field name (D.nullable dec), D.succeed Nothing ]


stateDecoder : D.Decoder CState
stateDecoder =
    D.succeed CState
        |> andMap (opt "load" D.bool)
        |> andMap
            (opt "health"
                (D.map2 HealthView
                    (D.field "health" Srne.healthDecoder)
                    (opt "since" D.int)
                )
            )
        |> andMap (opt "settings" settingsDecoder)
        |> andMap (opt "settingsAt" D.int)
        |> andMap (opt "recommended" recommendedDecoder)
        |> andMap (opt "backupReserveSoc" D.float)
        |> andMap (opt "acChargeWatts" D.float)
        |> andMap (opt "maxChargeSoc" D.float)
        |> andMap (opt "minDischargeSoc" D.float)
        |> andMap (opt "carPort" D.bool)
        |> andMap (opt "usb" D.bool)
        |> andMap (opt "switch" D.bool)
        |> andMap (opt "powerW" D.float)
        |> andMap (opt "name" D.string)


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


settingsDecoder : D.Decoder SrneSettings
settingsDecoder =
    D.map4 SrneSettings
        (D.field "systemVoltageSetting"
            (D.oneOf
                [ D.float |> D.map Fixed
                , D.string |> D.map (\_ -> Auto)
                ]
            )
        )
        (D.field "systemVoltageDetected" D.float)
        (D.field "volts" (D.dict D.float))
        (D.oneOf [ D.field "overDischargeDelayS" D.float, D.succeed 0 ])


recommendedDecoder : D.Decoder Recommended
recommendedDecoder =
    D.map3 Recommended
        (D.field "systemVoltage" D.float)
        (D.field "volts" (D.dict D.float))
        (D.oneOf [ D.field "overDischargeDelayS" D.float, D.succeed 0 ])



-- Update


type Msg
    = Loaded (Result Http.Error CState)
    | Retry
    | Close
    | ToggleSwitch String String Bool
    | SliderInput String Float
    | SliderCommit String String
    | AcCharge Float
    | Confirmed ( String, Bool )
    | Sent String (Result Http.Error D.Value)
    | ReloadLater
    | RestartClicked
    | RestartSent (Result Http.Error D.Value)
    | RestartPoll
    | RestartPolled Int (Result Http.Error CState)
    | Edit String String
    | ApplyRecommended
    | SaveClicked Bool
    | Saved Int (Result Http.Error D.Value)


cloudDown : String -> Bool
cloudDown msg =
    let
        m =
            String.toLower msg
    in
    List.any (\s -> String.contains s m) [ "code 1000", "server error", "timeout", "timed out", "timedout", "etimedout", "econnreset", "fetch failed", " 502", " 503", " 504", "502", "503", "504" ]


confirmId : Model -> String
confirmId model =
    "efc-" ++ model.deviceId ++ "-" ++ String.fromInt model.seq


toDraft : SrneSettings -> Dict String String
toDraft s =
    Srne.voltageKeys
        |> List.map (\k -> ( k, Fmt.toFixed 1 (Dict.get k s.volts |> Maybe.withDefault 0) ))
        |> (::) ( "delay", Fmt.jsNum s.overDischargeDelayS )
        |> Dict.fromList


withState : CState -> Model -> Model
withState s model =
    { model
        | state = Just s
        , loadError = Nothing
        , draft =
            case ( s.settings, model.dirty ) of
                ( Just st, False ) ->
                    Just (toDraft st)

                ( Just _, True ) ->
                    model.draft

                ( Nothing, _ ) ->
                    if model.draft == Nothing then
                        Nothing

                    else
                        model.draft
        , sliders = Dict.empty
    }


askConfirm : Model -> String -> Pending -> ( Model, Cmd Msg )
askConfirm model txt pending =
    let
        m =
            { model | seq = model.seq + 1, pending = Just pending }
    in
    ( m, Ports.confirmDialog ( confirmId m, txt ) )


doSend : Model -> String -> String -> E.Value -> (CState -> CState) -> ( Model, Cmd Msg )
doSend model key code val patch =
    ( { model | before = model.state, state = Maybe.map patch model.state, status = Just ( key, Busy ) }
    , command model.deviceId [ ( code, val ) ] (Sent key)
    )


command : String -> List ( String, E.Value ) -> (Result Http.Error D.Value -> msg) -> Cmd msg
command deviceId cmds toMsg =
    Api.sendJson "POST"
        ("/api/devices/" ++ deviceId ++ "/command")
        (E.object [ ( "commands", E.list (\( c, v ) -> E.object [ ( "code", E.string c ), ( "value", v ) ]) cmds ) ])
        D.value
        toMsg


errText : Http.Error -> String
errText e =
    Api.errorMessage e


{-| Returns True as the third value when the popover asks to be closed.
-}
update : Shared -> Msg -> Model -> ( Model, Cmd Msg, Bool )
update shared msg model =
    let
        t k v =
            Shared.tv shared k v

        none m =
            ( m, Cmd.none, False )

        cmd ( m, c ) =
            ( m, c, False )
    in
    case msg of
        Loaded (Ok s) ->
            none (withState s model)

        Loaded (Err e) ->
            none { model | loadError = Just (errText e) }

        Retry ->
            ( { model | loadError = Nothing }, load model.deviceId Loaded, False )

        Close ->
            ( model, Cmd.none, True )

        ToggleSwitch key code on ->
            let
                patch s =
                    case key of
                        "load" ->
                            { s | load = Just on }

                        "car" ->
                            { s | carPort = Just on }

                        "usb" ->
                            { s | usb = Just on }

                        "plug24" ->
                            { s | switch = Just on }

                        _ ->
                            s
            in
            if key == "load" && not on then
                cmd (askConfirm model (t "energyflow.controls.srneOffConfirm" []) (PendingSend key code (E.bool on) patch))

            else
                cmd (doSend model key code (E.bool on) patch)

        SliderInput key v ->
            none { model | sliders = Dict.insert key v model.sliders }

        SliderCommit key code ->
            case ( Dict.get key model.sliders, model.state ) of
                ( Just v, Just s ) ->
                    let
                        current =
                            sliderValue key s
                    in
                    if current /= Just v then
                        cmd (doSend model key code (E.float v) (setSlider key v))

                    else
                        none model

                _ ->
                    none model

        AcCharge w ->
            cmd (doSend model "acCharge" "acChgCfg" (E.float w) (\s -> { s | acChargeWatts = Just w }))

        Confirmed ( id, yes ) ->
            if id /= confirmId model then
                none model

            else
                case ( model.pending, yes ) of
                    ( Just (PendingSend key code val patch), True ) ->
                        cmd (doSend { model | pending = Nothing } key code val patch)

                    ( Just PendingRestart, True ) ->
                        ( { model | pending = Nothing, restart = RSending }
                        , command model.deviceId [ ( "restart", E.bool True ) ] RestartSent
                        , False
                        )

                    ( Just (PendingSave onlyLock), True ) ->
                        doSave shared { model | pending = Nothing } onlyLock

                    _ ->
                        none { model | pending = Nothing }

        Sent key (Ok _) ->
            ( { model | status = Just ( key, Done ), before = Nothing }
            , Process.sleep 4000 |> Task.perform (\_ -> ReloadLater)
            , False
            )

        Sent key (Err e) ->
            none
                { model
                    | state =
                        case model.before of
                            Just b ->
                                Just b

                            Nothing ->
                                model.state
                    , status = Just ( key, Failed (errText e) )
                }

        ReloadLater ->
            ( model, load model.deviceId Loaded, False )

        RestartClicked ->
            cmd (askConfirm model (t "energyflow.controls.srneRestartConfirm" []) PendingRestart)

        RestartSent (Ok _) ->
            ( { model | restart = RWaiting, restartUntil = shared.now + 2 * 60000 }
            , Process.sleep 10000 |> Task.perform (\_ -> RestartPoll)
            , False
            )

        RestartSent (Err e) ->
            none { model | restart = RError (errText e) }

        RestartPoll ->
            ( model, load model.deviceId (RestartPolled shared.now), False )

        RestartPolled at res ->
            let
                m =
                    case res of
                        Ok s ->
                            withState s model

                        Err _ ->
                            model

                cleared =
                    case res of
                        Ok s ->
                            case s.health |> Maybe.map (.health >> .state) of
                                Just Srne.Ok ->
                                    True

                                Just Srne.Warning ->
                                    True

                                _ ->
                                    False

                        Err _ ->
                            False
            in
            if cleared then
                none { m | restart = ROk }

            else if at >= model.restartUntil then
                none { m | restart = RStill }

            else
                ( m, Process.sleep 10000 |> Task.perform (\_ -> RestartPoll), False )

        Edit key v ->
            none { model | draft = Maybe.map (Dict.insert key v) model.draft, dirty = True, save = SIdle }

        ApplyRecommended ->
            case ( model.state |> Maybe.andThen .recommended, model.state |> Maybe.andThen .settings ) of
                ( Just r, Just s ) ->
                    none
                        { model
                            | draft =
                                Just
                                    (Srne.voltageKeys
                                        |> List.map (\k -> ( k, Fmt.toFixed 1 (Dict.get k r.volts |> Maybe.withDefault 0) ))
                                        |> (::) ( "delay", Fmt.jsNum r.overDischargeDelayS )
                                        |> Dict.fromList
                                    )
                            , lock24 =
                                if isLocked s then
                                    model.lock24

                                else
                                    True
                            , dirty = True
                            , save = SIdle
                        }

                _ ->
                    none model

        SaveClicked onlyLock ->
            case ( model.state |> Maybe.andThen .settings, model.draft ) of
                ( Just s, Just d ) ->
                    let
                        lines =
                            saveLines shared s d model onlyLock
                    in
                    cmd (askConfirm model (t "energyflow.controls.srneSettings.confirm" [] ++ "\n\n" ++ String.join "\n" lines) (PendingSave onlyLock))

                _ ->
                    none model

        Saved n (Ok res) ->
            let
                written =
                    D.decodeValue (D.field "written" (D.list D.value)) res |> Result.map List.length |> Result.withDefault n
            in
            ( { model | save = SOk (t "energyflow.controls.srneSettings.saved" [ ( "n", String.fromInt written ) ]), dirty = False, lock24 = False }
            , load model.deviceId Loaded
            , False
            )

        Saved _ (Err e) ->
            none { model | save = SError (errText e) }


sliderValue : String -> CState -> Maybe Float
sliderValue key s =
    case key of
        "reserve" ->
            s.backupReserveSoc

        "maxCharge" ->
            s.maxChargeSoc

        "minDischarge" ->
            s.minDischargeSoc

        _ ->
            Nothing


setSlider : String -> Float -> CState -> CState
setSlider key v s =
    case key of
        "reserve" ->
            { s | backupReserveSoc = Just v }

        "maxCharge" ->
            { s | maxChargeSoc = Just v }

        "minDischarge" ->
            { s | minDischargeSoc = Just v }

        _ ->
            s



-- SRNE settings logic


isLocked : SrneSettings -> Bool
isLocked s =
    s.systemVoltageSetting == Fixed 24


sysForCheck : Model -> SrneSettings -> Float
sysForCheck model s =
    if model.lock24 || isLocked s then
        24

    else
        s.systemVoltageDetected


sysLabel : Shared -> SrneSettings -> String
sysLabel shared s =
    case s.systemVoltageSetting of
        Auto ->
            Shared.tv shared "energyflow.controls.srneSettings.sysvAuto" [ ( "v", Fmt.jsNum s.systemVoltageDetected ) ]

        Fixed v ->
            Shared.tv shared "energyflow.controls.srneSettings.sysvFixed" [ ( "v", Fmt.jsNum v ) ]


jsNumber : String -> Maybe Float
jsNumber s =
    let
        tr =
            String.trim s
    in
    if tr == "" then
        Just 0

    else
        String.toFloat tr


changes : SrneSettings -> Dict String String -> List { key : String, from : String, to : String }
changes s d =
    let
        volts =
            Srne.voltageKeys
                |> List.filterMap
                    (\k ->
                        let
                            cur =
                                Dict.get k s.volts |> Maybe.withDefault 0
                        in
                        case Dict.get k d |> Maybe.andThen jsNumber of
                            Just to ->
                                if round (to * 10) /= round (cur * 10) then
                                    Just { key = k, from = Fmt.toFixed 1 cur ++ " V", to = Fmt.toFixed 1 to ++ " V" }

                                else
                                    Nothing

                            Nothing ->
                                Nothing
                    )

        delay =
            case Dict.get "delay" d |> Maybe.andThen jsNumber of
                Just dl ->
                    if dl /= s.overDischargeDelayS then
                        [ { key = "delay", from = Fmt.jsNum s.overDischargeDelayS ++ " s", to = Fmt.jsNum dl ++ " s" } ]

                    else
                        []

                Nothing ->
                    [ { key = "delay", from = Fmt.jsNum s.overDischargeDelayS ++ " s", to = "NaN s" } ]
    in
    volts ++ delay


errors : Shared -> Float -> Dict String String -> List String
errors shared sys d =
    let
        t k v =
            Shared.tv shared k v

        name k =
            t ("energyflow.controls.srneSettings.k." ++ k) []

        perKey =
            Srne.voltageKeys
                |> List.map
                    (\k ->
                        let
                            raw =
                                Dict.get k d |> Maybe.withDefault ""
                        in
                        case ( String.trim raw, String.toFloat (String.trim raw) ) of
                            ( "", _ ) ->
                                ( k, Nothing, [ t "energyflow.controls.srneSettings.notNumber" [ ( "name", name k ) ] ] )

                            ( _, Nothing ) ->
                                ( k, Nothing, [ t "energyflow.controls.srneSettings.notNumber" [ ( "name", name k ) ] ] )

                            ( _, Just v ) ->
                                let
                                    r =
                                        Srne.voltsToRaw v sys

                                    stored =
                                        toFloat (round (r * sys / 12)) / 10
                                in
                                if abs (stored - v) > 0.001 then
                                    let
                                        stp =
                                            sys / 120

                                        lo =
                                            toFloat (floor (v / stp + 1.0e-9)) * stp
                                    in
                                    ( k
                                    , Just r
                                    , [ t "energyflow.controls.srneSettings.errStep"
                                            [ ( "name", name k ), ( "step", Fmt.toFixed 1 stp ), ( "lo", Fmt.toFixed 1 lo ), ( "hi", Fmt.toFixed 1 (lo + stp) ) ]
                                      ]
                                    )

                                else
                                    ( k, Just r, [] )
                    )

        delayBad =
            case Dict.get "delay" d |> Maybe.andThen jsNumber of
                Just dl ->
                    dl /= toFloat (round dl) || dl < 0 || dl > 120

                Nothing ->
                    True

        bad =
            List.concatMap (\( _, _, e ) -> e) perKey
                ++ (if delayBad then
                        [ t "energyflow.controls.srneSettings.delayRange" [] ]

                    else
                        []
                   )
    in
    if not (List.isEmpty bad) then
        bad

    else
        let
            raw =
                perKey |> List.filterMap (\( k, r, _ ) -> Maybe.map (\x -> ( k, x )) r) |> Dict.fromList
        in
        Srne.problems raw sys
            |> List.map
                (\pr ->
                    case pr of
                        Srne.Range r ->
                            t "energyflow.controls.srneSettings.errRange" [ ( "name", name r.key ), ( "v", Fmt.jsNum r.volts ), ( "min", Fmt.jsNum r.min ), ( "max", Fmt.jsNum r.max ) ]

                        Srne.Order o ->
                            t
                                (if o.allowEqual then
                                    "energyflow.controls.srneSettings.errOrderGe"

                                 else
                                    "energyflow.controls.srneSettings.errOrder"
                                )
                                [ ( "upper", name o.upper ), ( "uv", Fmt.jsNum o.upperVolts ), ( "lower", name o.lower ), ( "lv", Fmt.jsNum o.lowerVolts ) ]
                )


saveLines : Shared -> SrneSettings -> Dict String String -> Model -> Bool -> List String
saveLines shared s d model onlyLock =
    let
        pendingLock =
            model.lock24 && not (isLocked s)
    in
    (if pendingLock || onlyLock then
        [ Shared.t shared "energyflow.controls.srneSettings.sysv" ++ ": " ++ sysLabel shared s ++ " → 24 V" ]

     else
        []
    )
        ++ (if onlyLock then
                []

            else
                changes s d |> List.map (\c -> Shared.t shared ("energyflow.controls.srneSettings.k." ++ c.key) ++ ": " ++ c.from ++ " → " ++ c.to)
           )


doSave : Shared -> Model -> Bool -> ( Model, Cmd Msg, Bool )
doSave shared model onlyLock =
    case ( model.state |> Maybe.andThen .settings, model.draft ) of
        ( Just s, Just d ) ->
            let
                pendingLock =
                    model.lock24 && not (isLocked s)

                ch =
                    changes s d

                volts =
                    ch
                        |> List.filter (\c -> c.key /= "delay")
                        |> List.filterMap (\c -> Dict.get c.key d |> Maybe.andThen jsNumber |> Maybe.map (\v -> ( c.key, E.float v )))

                fields =
                    (if pendingLock || onlyLock then
                        [ ( "systemVoltage", E.int 24 ) ]

                     else
                        []
                    )
                        ++ (if onlyLock then
                                []

                            else
                                (if List.isEmpty volts then
                                    []

                                 else
                                    [ ( "volts", E.object volts ) ]
                                )
                                    ++ (if List.any (\c -> c.key == "delay") ch then
                                            [ ( "overDischargeDelayS", E.float (Dict.get "delay" d |> Maybe.andThen jsNumber |> Maybe.withDefault 0) ) ]

                                        else
                                            []
                                       )
                           )

                n =
                    List.length (saveLines shared s d model onlyLock)
            in
            ( { model | save = SSaving }
            , command model.deviceId [ ( "settings", E.object fields ) ] (Saved n)
            , False
            )

        _ ->
            ( model, Cmd.none, False )



-- Subscriptions


isInside : String -> D.Decoder Bool
isInside popId =
    D.oneOf
        [ D.null False
        , D.map3 (\tid trig parent -> tid == Just popId || trig || parent)
            (D.maybe (D.at [ "dataset", "testid" ] D.string))
            (D.maybe (D.at [ "dataset", "controlTrigger" ] D.string) |> D.map (\m -> m /= Nothing))
            (D.oneOf [ D.field "parentElement" (D.lazy (\_ -> isInside popId)), D.succeed False ])
        ]


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.confirmAnswer Confirmed
        , if model.inline then
            Sub.none

          else
            Sub.batch
                [ Browser.Events.onKeyDown
                    (D.field "key" D.string
                        |> D.andThen
                            (\k ->
                                if k == "Escape" then
                                    D.succeed Close

                                else
                                    D.fail "other key"
                            )
                    )
                , Browser.Events.onMouseDown
                    (D.field "target" (isInside ("efc-" ++ kindName model.kind))
                        |> D.andThen
                            (\inside ->
                                if inside then
                                    D.fail "inside"

                                else
                                    D.succeed Close
                            )
                    )
                ]
        ]



-- View


placement : Kind -> List (Html.Attribute msg)
placement kind =
    case kind of
        SrneKind ->
            [ style "right" (String.fromFloat (((1600 - 1205) / 1600) * 100) ++ "%"), style "top" (String.fromFloat ((250 / 1080) * 100) ++ "%") ]

        EcoKind ->
            [ style "left" (String.fromFloat ((950 / 1600) * 100) ++ "%"), style "top" (String.fromFloat ((470 / 1080) * 100) ++ "%") ]

        FelicityKind ->
            [ style "left" (String.fromFloat ((490 / 1600) * 100) ++ "%"), style "top" (String.fromFloat ((300 / 1080) * 100) ++ "%") ]


acSteps : List Float
acSteps =
    [ 200, 400, 600, 800, 1000, 1200 ]


view : Shared -> Model -> Html Msg
view shared model =
    viewWith shared [] model


{-| `info`: read-only lines shown under the title (the Felicity's live numbers). -}
viewWith : Shared -> List (Html Msg) -> Model -> Html Msg
viewWith shared info model =
    let
        t k =
            Shared.t shared k

        title =
            case model.kind of
                SrneKind ->
                    t "energyflow.controls.srneTitle"

                EcoKind ->
                    t "energyflow.controls.ecoTitle"

                FelicityKind ->
                    t "energyflow.controls.felicityTitle"

        mark key =
            case model.status of
                Just ( k, Busy ) ->
                    if k == key then
                        span [ class "efc-status is-busy", testid ("efc-status-" ++ key), attribute "aria-label" (t "energyflow.controls.sending") ] []

                    else
                        text ""

                Just ( k, Done ) ->
                    if k == key then
                        span [ class "efc-status is-ok", testid ("efc-status-" ++ key) ] [ text "✓" ]

                    else
                        text ""

                _ ->
                    text ""

        busy key =
            model.status == Just ( key, Busy )
    in
    div
        ([ class
            (if model.inline then
                "efc-popover efc-inline"

             else
                "efc-popover"
            )
         , attribute "role" "dialog"
         , attribute "aria-label" title
         , tabindex -1
         , testid ("efc-" ++ kindName model.kind)
         ]
            ++ (if model.inline then
                    []

                else
                    placement model.kind
               )
        )
        (List.concat
            [ [ header [ class "efc-head" ]
                    [ strong [] [ text title ]
                    , button [ type_ "button", class "efc-close", onClick Close, attribute "aria-label" (t "energyflow.controls.close"), testid "efc-close" ] [ text "×" ]
                    ]
              ]
            , if model.kind == FelicityKind && not (List.isEmpty info) then
                [ div [ class "efc-info", testid "efc-felicity-info" ] info ]

              else
                []
            , case model.loadError of
                Just err ->
                    [ div [ class "efc-error", testid "efc-load-error" ]
                        [ p []
                            [ text
                                (if cloudDown err then
                                    t "energyflow.controls.cloudDown"

                                 else
                                    t "energyflow.controls.loadFailed" ++ " — " ++ err
                                )
                            ]
                        , button [ type_ "button", class "efc-retry", testid "efc-retry", onClick Retry ] [ text (t "energyflow.controls.retry") ]
                        ]
                    ]

                Nothing ->
                    []
            , if model.state == Nothing && model.loadError == Nothing then
                [ p [ class "efc-muted" ] [ text (t "energyflow.controls.loading") ] ]

              else
                []
            , case ( model.state, model.kind ) of
                ( Just s, FelicityKind ) ->
                    if model.deviceId == "" then
                        [ p [ class "efc-note", testid "efc-plug24-none" ] [ text (t "energyflow.controls.plug24None") ] ]

                    else
                        [ div [ class "efc-rows" ]
                            [ toggle shared
                                "plug24"
                                (Maybe.withDefault (t "energyflow.controls.plug24") s.name)
                                (Just
                                    (case ( s.switch, s.powerW ) of
                                        ( Just True, Just w ) ->
                                            if w > 5 then
                                                Shared.tv shared "energyflow.controls.plug24Drawing" [ ( "w", String.fromInt (round w) ) ]

                                            else
                                                t "energyflow.controls.plug24Hint"

                                        _ ->
                                            t "energyflow.controls.plug24Hint"
                                    )
                                )
                                s.switch
                                (busy "plug24")
                                (mark "plug24")
                                "switch_1"
                            ]
                        ]

                ( Just s, SrneKind ) ->
                    [ healthBlock shared model s.health
                    , div [ class "efc-rows" ]
                        [ toggle shared "load" (t "energyflow.controls.srneLoad") (Just (t "energyflow.controls.srneLoadHint")) s.load (busy "load") (mark "load") "load" ]
                    , settingsBlock shared model s
                    ]

                ( Just s, EcoKind ) ->
                    [ div [ class "efc-rows" ]
                        [ slider model "reserve" "watthConfig" (t "energyflow.controls.reserve") (t "energyflow.controls.reserveHint") 5 100 5 s.backupReserveSoc (mark "reserve")
                        , div [ class "efc-row", testid "efc-row-acCharge" ]
                            [ div [ class "efc-label" ] [ span [] [ text (t "energyflow.controls.acCharge") ], mark "acCharge" ]
                            , p [ class "efc-hint" ] [ text (t "energyflow.controls.acChargeHint") ]
                            , div [ class "efc-segments", attribute "role" "radiogroup", attribute "aria-label" (t "energyflow.controls.acCharge") ]
                                (acSteps
                                    |> List.map
                                        (\w ->
                                            let
                                                active =
                                                    s.acChargeWatts == Just w
                                            in
                                            button
                                                ([ type_ "button"
                                                 , attribute "role" "radio"
                                                 , attribute "aria-checked"
                                                    (if active then
                                                        "true"

                                                     else
                                                        "false"
                                                    )
                                                 , class
                                                    (if active then
                                                        "is-active"

                                                     else
                                                        ""
                                                    )
                                                 , testid ("efc-ac-" ++ Fmt.jsNum w)
                                                 ]
                                                    ++ (if active then
                                                            []

                                                        else
                                                            [ onClick (AcCharge w) ]
                                                       )
                                                )
                                                [ text (Fmt.jsNum w ++ " W") ]
                                        )
                                )
                            ]
                        , slider model "maxCharge" "upsConfig" (t "energyflow.controls.maxCharge") (t "energyflow.controls.maxChargeHint") 50 100 5 s.maxChargeSoc (mark "maxCharge")
                        , slider model "minDischarge" "dsgCfg" (t "energyflow.controls.minDischarge") (t "energyflow.controls.minDischargeHint") 0 30 5 s.minDischargeSoc (mark "minDischarge")
                        , toggle shared "car" (t "energyflow.controls.carPort") Nothing s.carPort (busy "car") (mark "car") "mpptCar"
                        , toggle shared "usb" (t "energyflow.controls.usb") Nothing s.usb (busy "usb") (mark "usb") "dcOutCfg"
                        , p [ class "efc-note", testid "efc-ac-note" ] [ text (t "energyflow.controls.acOutNote") ]
                        ]
                    ]

                _ ->
                    []
            , case model.status of
                Just ( _, Failed m ) ->
                    [ p [ class "efc-error", attribute "role" "alert", testid "efc-error" ]
                        [ text
                            (if cloudDown m then
                                t "energyflow.controls.cloudDownSend"

                             else
                                t "energyflow.controls.failed" ++ " — " ++ m
                            )
                        ]
                    ]

                _ ->
                    []
            ]
        )


healthBlock : Shared -> Model -> Maybe HealthView -> Html Msg
healthBlock shared model view_ =
    let
        t k =
            Shared.t shared k

        h =
            Maybe.map .health view_

        state =
            h |> Maybe.map .state |> Maybe.withDefault Srne.Ok

        busy =
            model.restart == RSending || model.restart == RWaiting

        showRestart =
            case h of
                Just hh ->
                    (hh.canRestart || model.restart /= RIdle) && state /= Srne.BatteryDisconnected

                Nothing ->
                    False

        severity =
            case state of
                Srne.Ok ->
                    "ok"

                Srne.Warning ->
                    "warning"

                _ ->
                    "error"
    in
    section [ class ("efc-health is-" ++ severity), testid "efc-srne-health", attribute "data-state" (Srne.stateKey state) ]
        ((if state == Srne.Ok then
            [ p [ class "efc-health-title", testid "efc-srne-health-title" ] [ text ("✓ " ++ t "energyflow.controls.srneHealthy") ] ]

          else
            let
                hh =
                    Maybe.withDefault { state = state, faults = [], canRestart = False } h
            in
            [ p [ class "efc-health-title", testid "efc-srne-health-title" ]
                [ text
                    (if state == Srne.Warning then
                        "⚠ " ++ t "energyflow.srneFault.warning"

                     else
                        t ("energyflow.srneFault." ++ Srne.stateKey state)
                    )
                , case view_ |> Maybe.andThen .since of
                    Just since ->
                        span [ class "efc-health-since" ] [ text (" · " ++ Shared.tv shared "energyflow.srneFault.since" [ ( "ago", Fmt.fmtDuration (shared.now - since) ) ]) ]

                    Nothing ->
                        text ""
                ]
            ]
                ++ (if List.isEmpty hh.faults then
                        []

                    else
                        [ ul [ class "efc-health-faults", testid "efc-srne-faults" ]
                            (List.map (\fl -> li [ class ("is-" ++ fl.severity) ] [ text (faultName shared fl) ]) hh.faults)
                        ]
                   )
                ++ [ p [ class "efc-hint", testid "efc-srne-help" ] [ text (t ("energyflow.srneFault.help." ++ Srne.stateKey state)) ] ]
                ++ (if state == Srne.Stuck && not hh.canRestart then
                        [ ol [ class "efc-powercycle", testid "efc-srne-powercycle" ]
                            (List.map (\n -> li [] [ text (t ("energyflow.srneFault.powerCycleStep" ++ String.fromInt n)) ]) [ 1, 2, 3 ])
                        ]

                    else
                        []
                   )
         )
            ++ (if showRestart then
                    [ div [ class "efc-restart" ]
                        ([ button [ type_ "button", class "efc-restart-btn", testid "efc-srne-restart", disabled busy, onClick RestartClicked ]
                            [ if busy then
                                span [ class "efc-status is-busy", attribute "aria-hidden" "true" ] []

                              else
                                text "↻"
                            , text (" " ++ t "energyflow.controls.srneRestart")
                            ]
                         ]
                            ++ (case model.restart of
                                    RIdle ->
                                        [ p [ class "efc-hint" ] [ text (t "energyflow.controls.srneRestartHint") ] ]

                                    phase ->
                                        let
                                            ( cls, msg ) =
                                                case phase of
                                                    RSending ->
                                                        ( "sending", t "energyflow.controls.srneRestarting" )

                                                    RWaiting ->
                                                        ( "waiting", t "energyflow.controls.srneRestartWaiting" )

                                                    ROk ->
                                                        ( "ok", "✓ " ++ t "energyflow.controls.srneRestartOk" )

                                                    RStill ->
                                                        ( "still", t "energyflow.controls.srneRestartStill" )

                                                    RError e ->
                                                        ( "error", Shared.tv shared "energyflow.controls.srneRestartFailed" [ ( "error", e ) ] )

                                                    RIdle ->
                                                        ( "idle", "" )
                                        in
                                        [ p [ class ("efc-restart-msg is-" ++ cls), attribute "role" "status", testid "efc-srne-restart-status" ] [ text msg ] ]
                               )
                        )
                    ]

                else
                    []
               )
        )


faultName : Shared -> Srne.Fault -> String
faultName shared fl =
    let
        key =
            "energyflow.srneFault.code." ++ fl.key

        s =
            Shared.t shared key
    in
    if s == key then
        Shared.tv shared "energyflow.srneFault.code.unknown" [ ( "bit", String.fromInt fl.bit ) ]

    else
        s


toggle : Shared -> String -> String -> Maybe String -> Maybe Bool -> Bool -> Html Msg -> String -> Html Msg
toggle shared id lbl hint current busy mark code =
    div [ class "efc-row", testid ("efc-row-" ++ id) ]
        ([ div [ class "efc-label" ]
            [ span [] [ text lbl ]
            , mark
            , button
                ([ type_ "button"
                 , attribute "role" "switch"
                 , attribute "aria-checked"
                    (if current == Just True then
                        "true"

                     else
                        "false"
                    )
                 , attribute "aria-label" lbl
                 , disabled (current == Nothing || busy)
                 , class
                    (if current == Just True then
                        "efc-switch is-on"

                     else
                        "efc-switch "
                    )
                 , testid ("efc-switch-" ++ id)
                 ]
                    ++ (case current of
                            Just v ->
                                [ onClick (ToggleSwitch id code (not v)) ]

                            Nothing ->
                                []
                       )
                )
                [ i [] []
                , b []
                    [ text
                        (case current of
                            Nothing ->
                                "—"

                            Just True ->
                                Shared.t shared "energyflow.controls.on"

                            Just False ->
                                Shared.t shared "energyflow.controls.off"
                        )
                    ]
                ]
            ]
         ]
            ++ (case hint of
                    Just h ->
                        [ p [ class "efc-hint" ] [ text h ] ]

                    Nothing ->
                        []
               )
        )


slider : Model -> String -> String -> String -> String -> Float -> Float -> Float -> Maybe Float -> Html Msg -> Html Msg
slider model id code lbl hint mn mx stp current mark =
    let
        draft =
            case Dict.get id model.sliders of
                Just d ->
                    Just d

                Nothing ->
                    current
    in
    div [ class "efc-row", testid ("efc-row-" ++ id) ]
        [ div [ class "efc-label" ]
            [ span [] [ text lbl ]
            , mark
            , output [ testid ("efc-value-" ++ id) ]
                [ text
                    (case draft of
                        Nothing ->
                            "—"

                        Just d ->
                            Fmt.jsNum d ++ "%"
                    )
                ]
            ]
        , p [ class "efc-hint" ] [ text hint ]
        , input
            [ type_ "range"
            , Html.Attributes.min (Fmt.jsNum mn)
            , Html.Attributes.max (Fmt.jsNum mx)
            , step (Fmt.jsNum stp)
            , value (Fmt.jsNum (Maybe.withDefault mn draft))
            , disabled (current == Nothing)
            , attribute "aria-label" lbl
            , testid ("efc-slider-" ++ id)
            , onInput (\s -> SliderInput id (String.toFloat s |> Maybe.withDefault mn))
            , on "change" (D.succeed (SliderCommit id code))
            ]
            []
        ]


settingsBlock : Shared -> Model -> CState -> Html Msg
settingsBlock shared model s =
    let
        t k =
            Shared.t shared k
    in
    case ( s.settings, model.draft ) of
        ( Just st, Just d ) ->
            let
                locked =
                    isLocked st

                sys =
                    sysForCheck model st

                errs =
                    errors shared sys d

                ch =
                    changes st d

                pendingLock =
                    model.lock24 && not locked

                saving =
                    model.save == SSaving

                canSave =
                    (not (List.isEmpty ch) || pendingLock) && List.isEmpty errs && not saving

                misdetected =
                    case s.recommended of
                        Just r ->
                            not locked && st.systemVoltageDetected /= r.systemVoltage

                        Nothing ->
                            False

                row key =
                    label [ class "efc-set-row" ]
                        [ span [] [ text (t ("energyflow.controls.srneSettings.k." ++ key)) ]
                        , span [ class "efc-set-input" ]
                            [ input
                                [ type_ "number"
                                , attribute "inputmode" "decimal"
                                , step (Fmt.jsNum (sys / 120))
                                , Html.Attributes.min (Fmt.jsNum (7 * sys / 12))
                                , Html.Attributes.max (Fmt.jsNum (17 * sys / 12))
                                , value (Dict.get key d |> Maybe.withDefault "")
                                , onInput (Edit key)
                                , testid ("efc-srne-set-" ++ key)
                                , disabled saving
                                ]
                                []
                            , i [] [ text "V" ]
                            ]
                        ]
            in
            section [ class "efc-settings", testid "efc-srne-settings" ]
                (List.concat
                    [ [ p [ class "efc-settings-title" ] [ text (t "energyflow.controls.srneSettings.title") ]
                      , p [ class "efc-hint" ] [ text (t "energyflow.controls.srneSettings.hint") ]
                      , div
                            [ class
                                (if misdetected then
                                    "efc-set-sysv is-alert"

                                 else
                                    "efc-set-sysv"
                                )
                            ]
                            ([ span [] [ text (t "energyflow.controls.srneSettings.sysv") ]
                             , b [ testid "efc-srne-sysv" ]
                                [ text
                                    ((if misdetected then
                                        "⚠ "

                                      else
                                        ""
                                     )
                                        ++ sysLabel shared st
                                    )
                                ]
                             ]
                                ++ (if locked then
                                        []

                                    else
                                        [ button [ type_ "button", class "efc-restart-btn", testid "efc-srne-lock24", disabled saving, onClick (SaveClicked True) ]
                                            [ text (t "energyflow.controls.srneSettings.lock24") ]
                                        ]
                                   )
                            )
                      ]
                    , if locked then
                        []

                      else
                        [ p [ class "efc-hint", testid "efc-srne-lock24-hint" ] [ text (t "energyflow.controls.srneSettings.lock24Hint") ] ]
                    , [ p [ class "efc-set-group" ] [ text (t "energyflow.controls.srneSettings.loadGroup") ] ]
                    , List.map row Srne.loadKeys
                    , [ label [ class "efc-set-row" ]
                            [ span [] [ text (t "energyflow.controls.srneSettings.k.delay") ]
                            , span [ class "efc-set-input" ]
                                [ input
                                    [ type_ "number"
                                    , attribute "inputmode" "numeric"
                                    , step "1"
                                    , Html.Attributes.min "0"
                                    , Html.Attributes.max "120"
                                    , value (Dict.get "delay" d |> Maybe.withDefault "")
                                    , onInput (Edit "delay")
                                    , testid "efc-srne-set-delay"
                                    , disabled saving
                                    ]
                                    []
                                , i [] [ text "s" ]
                                ]
                            ]
                      , details [ class "efc-set-details", testid "efc-srne-charging" ]
                            (summary [] [ text (t "energyflow.controls.srneSettings.chargeGroup") ] :: List.map row Srne.chargeKeys)
                      ]
                    , if List.isEmpty errs then
                        []

                      else
                        [ ul [ class "efc-set-errors", attribute "role" "alert", testid "efc-srne-settings-errors" ]
                            (List.map (\e -> li [] [ text e ]) errs)
                        ]
                    , [ div [ class "efc-set-actions" ]
                            ((case s.recommended of
                                Just _ ->
                                    [ button [ type_ "button", class "efc-set-secondary", testid "efc-srne-apply-recommended", disabled saving, onClick ApplyRecommended ]
                                        [ text (t "energyflow.controls.srneSettings.recommended") ]
                                    ]

                                Nothing ->
                                    []
                             )
                                ++ [ button [ type_ "button", class "efc-restart-btn", testid "efc-srne-save", disabled (not canSave), onClick (SaveClicked False) ]
                                        [ if saving then
                                            span [ class "efc-status is-busy", attribute "aria-hidden" "true" ] []

                                          else
                                            text ""
                                        , text (" " ++ t "energyflow.controls.srneSettings.save")
                                        ]
                                   ]
                            )
                      ]
                    , case model.save of
                        SIdle ->
                            []

                        phase ->
                            let
                                ( cls, msg ) =
                                    case phase of
                                        SSaving ->
                                            ( "waiting", t "energyflow.controls.srneSettings.saving" )

                                        SOk m ->
                                            ( "ok", "✓ " ++ m )

                                        SError e ->
                                            ( "error", Shared.tv shared "energyflow.controls.srneSettings.failed" [ ( "error", e ) ] )

                                        SIdle ->
                                            ( "", "" )
                            in
                            [ p [ class ("efc-restart-msg is-" ++ cls), attribute "role" "status", testid "efc-srne-settings-status" ] [ text msg ] ]
                    , case s.settingsAt of
                        Just at ->
                            [ p [ class "efc-muted efc-set-age" ] [ text (Shared.tv shared "energyflow.controls.srneSettings.readAgo" [ ( "ago", Fmt.fmtDuration (shared.now - at) ) ]) ] ]

                        Nothing ->
                            []
                    ]
                )

        _ ->
            section [ class "efc-settings", testid "efc-srne-settings" ]
                [ p [ class "efc-settings-title" ] [ text (t "energyflow.controls.srneSettings.title") ]
                , p [ class "efc-muted", testid "efc-srne-settings-unavailable" ] [ text (t "energyflow.controls.srneSettings.unavailable") ]
                ]
