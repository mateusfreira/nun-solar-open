module Pages.Onboarding.Step exposing
    ( Added
    , DeviceStatus
    , Model
    , Msg
    , Out(..)
    , init
    , isSettled
    , pollStatuses
    , statusDecoder
    , subscriptions
    , update
    , view
    )

{-| One connector, start to finish, on one screen (React onboarding/ConnectorStep.tsx
and AiPrompt.tsx): what you need, how to get it, the AI prompt, then connect →
pick what was found → watch it go live.
-}

import Api
import Dict exposing (Dict)
import Html exposing (Html, a, button, div, footer, form, h2, h3, header, i, input, label, li, ol, option, p, pre, section, select, span, text, ul)
import Html.Attributes exposing (attribute, checked, class, disabled, for, href, id, placeholder, rel, selected, spellcheck, tabindex, target, type_, value)
import Html.Events exposing (onCheck, onClick, onInput, preventDefaultOn)
import Http
import I18n
import Json.Decode as D
import Json.Encode as E
import Pages.Onboarding.Catalogue as Cat exposing (FieldKind(..), Flow(..), PromptMode(..), Provider)
import Pages.Onboarding.Parts as Parts
import Ports
import Process
import Set exposing (Set)
import Shared exposing (Shared, testid)
import Task
import Time
import Url



-- TYPES


type Phase
    = FormPhase
    | Found
    | Live


type alias FoundDevice =
    { key : String
    , name : String
    , model : Maybe String
    , detail : Maybe String
    , mode : Maybe String
    , online : Maybe Bool
    , alreadyAdded : Bool
    }


type alias ConnectResult =
    { sessionId : String
    , accountLabel : String
    , devices : List FoundDevice
    , warnings : List ( String, String )
    }


type alias ScanItem =
    { host : String, name : Maybe String, alreadyAdded : Bool }


type alias Added =
    { id : String, name : String }


type alias Failure =
    { key : String, name : String, error : Maybe String }


type alias DeviceStatus =
    { id : String
    , state : String
    , summary : Maybe String
    , error : Maybe String
    , expectedSeconds : Int
    }


type alias ProviderState =
    { connected : Bool, accountLabel : Maybe String }


type alias Problem =
    { message : String, field : Maybe String }


type alias Model =
    { provider : Provider
    , authRequired : Bool
    , phase : Phase
    , values : Dict String String
    , busy : Maybe String
    , error : Maybe Problem
    , invalid : List String
    , useOther : Bool
    , result : Maybe ConnectResult
    , picked : Dict String Bool
    , names : Dict String String
    , added : List Added
    , failures : List Failure
    , scan : Maybe (List ScanItem)
    , aiWaiting : Bool
    , byAi : Bool
    , aiBaseline : Maybe (Set String)
    , shown : Set String
    , statuses : Dict String DeviceStatus
    , pollGen : Int
    , promptOpen : Bool
    , copied : Maybe Bool
    }


type Out
    = Next (List Added)
    | Skip
    | Changed
    | Navigate String


type OnboardingError
    = OnboardingError String String (Maybe String)


type Msg
    = SetValue String String
    | ToggleShown String
    | Connect Bool
    | Connected (Result OnboardingError ConnectResult)
    | RunScan
    | Scanned (Result OnboardingError (List ScanItem))
    | PickHost String
    | UseOther
    | Pick String Bool
    | Rename String String
    | AddChosen
    | AddedResult (Result OnboardingError (List ( Bool, Failure, Maybe String )))
    | BackToForm
    | GotStatuses Int (Result Http.Error (List DeviceStatus))
    | PollAgain Int
    | NextClicked
    | SkipClicked
    | CopyPrompt
    | FromJs D.Value
    | TogglePrompt
    | AiCheck
    | AiDevices (Result Http.Error (List Api.Device))
    | GoSettings



-- INIT


init : Bool -> Provider -> Model
init authRequired provider =
    { provider = provider
    , authRequired = authRequired
    , phase = FormPhase
    , values = Cat.defaults provider
    , busy = Nothing
    , error = Nothing
    , invalid = []
    , useOther = False
    , result = Nothing
    , picked = Dict.empty
    , names = Dict.empty
    , added = []
    , failures = []
    , scan = Nothing
    , aiWaiting = False
    , byAi = False
    , aiBaseline = Nothing
    , shown = Set.empty
    , statuses = Dict.empty
    , pollGen = 0
    , promptOpen = False
    , copied = Nothing
    }



-- HTTP


errorBodyDecoder : D.Decoder ( String, String, Maybe String )
errorBodyDecoder =
    D.map3 (\c e f -> ( c, e, f ))
        (D.oneOf [ D.field "code" D.string, D.succeed "failed" ])
        (D.oneOf [ D.field "error" D.string, D.succeed "" ])
        (D.maybe (D.field "field" D.string))


{-| POST to an onboarding endpoint: a failure keeps the server's code and field.
-}
onboardingPost : String -> E.Value -> D.Decoder a -> (Result OnboardingError a -> msg) -> Cmd msg
onboardingPost url body decoder toMsg =
    Http.request
        { method = "POST"
        , headers = []
        , url = url
        , body = Http.jsonBody body
        , expect =
            Http.expectStringResponse toMsg
                (\resp ->
                    case resp of
                        Http.GoodStatus_ _ s ->
                            D.decodeString decoder s |> Result.mapError (\e -> OnboardingError "failed" (D.errorToString e) Nothing)

                        Http.BadStatus_ meta s ->
                            case D.decodeString errorBodyDecoder s of
                                Ok ( code, msg, fieldName ) ->
                                    Err
                                        (OnboardingError code
                                            (if msg == "" then
                                                "Request failed (" ++ String.fromInt meta.statusCode ++ ")"

                                             else
                                                msg
                                            )
                                            fieldName
                                        )

                                Err _ ->
                                    Err (OnboardingError "failed" ("Request failed (" ++ String.fromInt meta.statusCode ++ ")") Nothing)

                        _ ->
                            Err (OnboardingError "unreachable" "NunSolar did not answer. Check that the server is running." Nothing)
                )
        , timeout = Nothing
        , tracker = Nothing
        }


foundDecoder : D.Decoder FoundDevice
foundDecoder =
    D.map7 FoundDevice
        (D.field "key" D.string)
        (D.field "name" D.string)
        (D.maybe (D.field "model" D.string))
        (D.maybe (D.field "detail" D.string))
        (D.maybe (D.field "mode" D.string))
        (D.maybe (D.field "online" D.bool))
        (D.oneOf [ D.field "alreadyAdded" D.bool, D.succeed False ])


connectDecoder : D.Decoder ConnectResult
connectDecoder =
    D.map4 ConnectResult
        (D.field "sessionId" D.string)
        (D.oneOf [ D.at [ "account", "label" ] D.string, D.succeed "" ])
        (D.oneOf [ D.field "devices" (D.list foundDecoder), D.succeed [] ])
        (D.oneOf [ D.field "warnings" (D.list (D.map2 Tuple.pair (D.field "code" D.string) (D.field "message" D.string))), D.succeed [] ])


scanDecoder : D.Decoder (List ScanItem)
scanDecoder =
    D.field "found"
        (D.list
            (D.map3 ScanItem
                (D.field "host" D.string)
                (D.maybe (D.field "name" D.string))
                (D.oneOf [ D.field "alreadyAdded" D.bool, D.succeed False ])
            )
        )


addDecoder : D.Decoder (List ( Bool, Failure, Maybe String ))
addDecoder =
    D.field "results"
        (D.list
            (D.map5 (\ok key name err devId -> ( ok, { key = key, name = name, error = err }, devId ))
                (D.oneOf [ D.field "ok" D.bool, D.succeed False ])
                (D.oneOf [ D.field "key" D.string, D.succeed "" ])
                (D.oneOf [ D.field "name" D.string, D.succeed "" ])
                (D.maybe (D.field "error" D.string))
                (D.maybe (D.field "deviceId" D.string))
            )
        )


statusDecoder : D.Decoder (List DeviceStatus)
statusDecoder =
    D.field "devices"
        (D.list
            (D.map5 DeviceStatus
                (D.field "id" D.string)
                (D.oneOf [ D.field "state" D.string, D.succeed "waiting" ])
                (D.maybe (D.field "summary" D.string))
                (D.maybe (D.field "error" D.string))
                (D.oneOf [ D.field "expectedSeconds" D.int, D.succeed 30 ])
            )
        )


pollStatuses : List String -> (Result Http.Error (List DeviceStatus) -> msg) -> Cmd msg
pollStatuses ids toMsg =
    Api.getJson ("/api/onboarding/status?ids=" ++ String.join "," ids) statusDecoder toMsg


isSettled : Maybe DeviceStatus -> Bool
isSettled s =
    case s of
        Just st ->
            List.member st.state [ "live", "ready", "failed" ]

        Nothing ->
            False



-- UPDATE


serverWorded : List String
serverWorded =
    [ "invalid_input", "failed" ]


explain : Shared -> Provider -> OnboardingError -> Problem
explain shared p (OnboardingError code msg fieldName) =
    { message =
        if List.member code serverWorded then
            msg

        else
            Shared.tv shared ("onboarding.error." ++ code) [ ( "brand", p.brand ) ]
    , field = fieldName
    }


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Out )
update shared msg model =
    let
        p =
            model.provider

        just m =
            ( m, Cmd.none, [] )
    in
    case msg of
        SetValue k v ->
            just { model | values = Dict.insert k v model.values, invalid = List.filter ((/=) k) model.invalid }

        ToggleShown k ->
            just
                { model
                    | shown =
                        if Set.member k model.shown then
                            Set.remove k model.shown

                        else
                            Set.insert k model.shown
                }

        Connect withCredentials ->
            let
                missing =
                    if withCredentials then
                        Cat.missingFields p model.values

                    else
                        []
            in
            if withCredentials && not (List.isEmpty missing) then
                just { model | error = Just { message = Shared.t shared "onboarding.error.missing", field = Nothing }, invalid = missing }

            else
                let
                    creds =
                        model.values
                            |> Dict.toList
                            |> List.map (\( k, v ) -> ( k, String.trim v ))
                            |> List.filter (\( _, v ) -> v /= "")
                            |> List.filter (\( k, _ ) -> List.any (\f -> f.key == k) p.fields)

                    ordered =
                        p.fields |> List.filterMap (\f -> List.filter (\( k, _ ) -> k == f.key) creds |> List.head)

                    body =
                        if withCredentials then
                            E.object [ ( "credentials", E.object (List.map (\( k, v ) -> ( k, E.string v )) ordered) ) ]

                        else
                            E.object []
                in
                ( { model | error = Nothing, invalid = missing, busy = Just "connect" }
                , onboardingPost ("/api/onboarding/" ++ p.id ++ "/connect") body connectDecoder Connected
                , []
                )

        Connected (Ok res) ->
            just
                { model
                    | busy = Nothing
                    , result = Just res
                    , picked = res.devices |> List.map (\d -> ( d.key, not d.alreadyAdded )) |> Dict.fromList
                    , names = res.devices |> List.map (\d -> ( d.key, d.name )) |> Dict.fromList
                    , phase = Found
                }

        Connected (Err e) ->
            let
                problem =
                    explain shared p e
            in
            just
                { model
                    | busy = Nothing
                    , error = Just problem
                    , invalid =
                        case problem.field of
                            Just f ->
                                [ f ]

                            Nothing ->
                                []
                }

        RunScan ->
            ( { model | error = Nothing, busy = Just "scan" }, onboardingPost ("/api/onboarding/" ++ p.id ++ "/scan") (E.object []) scanDecoder Scanned, [] )

        Scanned (Ok items) ->
            just { model | busy = Nothing, scan = Just items }

        Scanned (Err e) ->
            just { model | busy = Nothing, error = Just (explain shared p e) }

        PickHost h ->
            update shared (SetValue "host" h) model

        UseOther ->
            just { model | useOther = True }

        Pick key on ->
            just { model | picked = Dict.insert key on model.picked }

        Rename key name ->
            just { model | names = Dict.insert key name model.names }

        AddChosen ->
            case model.result of
                Just res ->
                    let
                        chosen =
                            chosenOf model
                    in
                    if List.isEmpty chosen then
                        just model

                    else
                        ( { model | error = Nothing, busy = Just "add" }
                        , onboardingPost ("/api/onboarding/" ++ p.id ++ "/devices")
                            (E.object
                                [ ( "sessionId", E.string res.sessionId )
                                , ( "devices"
                                  , E.list
                                        (\d ->
                                            let
                                                n =
                                                    String.trim (Dict.get d.key model.names |> Maybe.withDefault d.name)
                                            in
                                            E.object
                                                [ ( "key", E.string d.key )
                                                , ( "name"
                                                  , E.string
                                                        (if n == "" then
                                                            d.name

                                                         else
                                                            n
                                                        )
                                                  )
                                                ]
                                        )
                                        chosen
                                  )
                                ]
                            )
                            addDecoder
                            AddedResult
                        , []
                        )

                Nothing ->
                    just model

        AddedResult (Ok results) ->
            let
                ok =
                    List.filterMap
                        (\( isOk, f, devId ) ->
                            case ( isOk, devId ) of
                                ( True, Just d ) ->
                                    Just { id = d, name = f.name }

                                _ ->
                                    Nothing
                        )
                        results

                m2 =
                    { model
                        | busy = Nothing
                        , added = model.added ++ ok
                        , failures = results |> List.filter (\( isOk, _, _ ) -> not isOk) |> List.map (\( _, f, _ ) -> f)
                        , phase = Live
                    }

                ( m3, c3 ) =
                    restartPolling m2
            in
            ( m3, c3, [ Changed ] )

        AddedResult (Err e) ->
            just { model | busy = Nothing, error = Just (explain shared p e) }

        BackToForm ->
            just { model | phase = FormPhase, result = Nothing }

        GotStatuses gen result ->
            if gen /= model.pollGen then
                just model

            else
                case result of
                    Ok list ->
                        let
                            statuses =
                                list |> List.map (\s -> ( s.id, s )) |> Dict.fromList

                            done =
                                List.length list >= List.length model.added && List.all (\s -> isSettled (Just s)) list

                            m2 =
                                { model | statuses = statuses }

                            allSettled =
                                not (List.isEmpty m2.added) && List.all (\d -> isSettled (Dict.get d.id statuses)) m2.added

                            m3 =
                                if allSettled then
                                    { m2 | aiWaiting = False }

                                else
                                    m2
                        in
                        ( m3
                        , if done then
                            Cmd.none

                          else
                            Process.sleep 2000 |> Task.perform (\_ -> PollAgain gen)
                        , []
                        )

                    Err _ ->
                        ( model, Process.sleep 2000 |> Task.perform (\_ -> PollAgain gen), [] )

        PollAgain gen ->
            if gen /= model.pollGen || List.isEmpty model.added then
                just model

            else
                ( model, pollStatuses (List.map .id model.added) (GotStatuses gen), [] )

        NextClicked ->
            ( model, Cmd.none, [ Next model.added ] )

        SkipClicked ->
            ( model, Cmd.none, [ Skip ] )

        CopyPrompt ->
            ( model, Ports.js (E.object [ ( "kind", E.string "devices.copy" ), ( "text", E.string (prompt shared model) ) ]), [] )

        FromJs v ->
            case D.decodeValue (D.map2 Tuple.pair (D.field "kind" D.string) (D.oneOf [ D.field "ok" D.bool, D.succeed False ])) v of
                Ok ( "devices.copied", ok ) ->
                    let
                        m2 =
                            { model
                                | copied = Just ok
                                , promptOpen =
                                    if ok then
                                        model.promptOpen

                                    else
                                        True
                            }
                    in
                    if ok && promptMode model == Api then
                        ( { m2 | aiBaseline = Nothing, aiWaiting = True }, Task.succeed () |> Task.perform (\_ -> AiCheck), [] )

                    else
                        just m2

                _ ->
                    just model

        TogglePrompt ->
            just { model | promptOpen = not model.promptOpen }

        AiCheck ->
            if model.aiWaiting then
                ( model, Api.getDevices AiDevices, [] )

            else
                just model

        AiDevices (Ok devices) ->
            if not model.aiWaiting then
                just model

            else
                let
                    mine =
                        List.filter (\d -> List.member d.kind p.deviceTypes) devices
                in
                case model.aiBaseline of
                    Nothing ->
                        just { model | aiBaseline = Just (Set.fromList (List.map .id mine)) }

                    Just base ->
                        let
                            fresh =
                                List.filter (\d -> not (Set.member d.id base)) mine
                        in
                        if List.isEmpty fresh then
                            just model

                        else
                            let
                                newOnes =
                                    fresh |> List.filter (\d -> not (List.any (\a -> a.id == d.id) model.added)) |> List.map (\d -> { id = d.id, name = d.name })

                                ( m2, c2 ) =
                                    restartPolling
                                        { model
                                            | aiBaseline = Just (List.foldl (\d s -> Set.insert d.id s) base fresh)
                                            , added = model.added ++ newOnes
                                            , byAi = True
                                            , phase = Live
                                        }
                            in
                            ( m2, c2, [ Changed ] )

        AiDevices (Err _) ->
            just model

        GoSettings ->
            ( model, Cmd.none, [ Navigate "/settings" ] )


restartPolling : Model -> ( Model, Cmd Msg )
restartPolling model =
    let
        gen =
            model.pollGen + 1
    in
    if List.isEmpty model.added then
        ( { model | pollGen = gen }, Cmd.none )

    else
        ( { model | pollGen = gen }, pollStatuses (List.map .id model.added) (GotStatuses gen) )


chosenOf : Model -> List FoundDevice
chosenOf model =
    model.result
        |> Maybe.map .devices
        |> Maybe.withDefault []
        |> List.filter (\d -> not d.alreadyAdded && Dict.get d.key model.picked == Just True)


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.fromJs FromJs
        , if model.aiWaiting then
            Time.every 2500 (\_ -> AiCheck)

          else
            Sub.none
        ]



-- PROMPT


origin : Shared -> String
origin shared =
    let
        u =
            shared.url
    in
    (case u.protocol of
        Url.Https ->
            "https://"

        Url.Http ->
            "http://"
    )
        ++ u.host
        ++ (case u.port_ of
                Just port_ ->
                    ":" ++ String.fromInt port_

                Nothing ->
                    ""
           )


promptMode : Model -> PromptMode
promptMode model =
    if model.authRequired || model.provider.flow == Handoff then
        Guide

    else
        Api


prompt : Shared -> Model -> String
prompt shared model =
    let
        p =
            model.provider

        t =
            Shared.t shared
    in
    Cat.agentPrompt
        { provider = p
        , baseUrl = origin shared
        , mode = promptMode model
        , replyLanguage =
            if shared.i18n.locale == I18n.PtBR then
                "Brazilian Portuguese"

            else
                "English"
        , text =
            { needs = List.range 1 p.needs |> List.map (\n -> t ("onboarding." ++ p.id ++ ".need." ++ String.fromInt n))
            , howTo = List.range 1 p.howToSteps |> List.map (\n -> t ("onboarding." ++ p.id ++ ".howto." ++ String.fromInt n))
            , fieldLabels = p.fields |> List.map (\f -> ( f.key, t ("onboarding." ++ p.id ++ ".field." ++ f.key) )) |> Dict.fromList
            }
        }



-- VIEW


view : Shared -> { connected : Bool, accountLabel : Maybe String, nextLabel : String } -> Model -> Html Msg
view shared ctx model =
    let
        p =
            model.provider

        t =
            Shared.t shared

        tv =
            Shared.tv shared

        connectedAccount =
            ctx.connected && not model.useOther

        handoff =
            p.flow == Handoff

        nearby =
            p.flow == Nearby

        showForm =
            not handoff && not connectedAccount && not nearby

        mode =
            promptMode model

        busyIs k =
            model.busy == Just k

        anyBusy =
            model.busy /= Nothing

        spinning label =
            [ Parts.spinner "Loading", text (" " ++ label) ]
    in
    section [ class "ob-step", testid ("ob-step-" ++ p.id), attribute "data-phase" (phaseName model.phase) ]
        [ header [ class "ob-step-head" ]
            [ Parts.brandMark p.id p.brand "lg"
            , div []
                [ h2 [] [ text p.brand ]
                , p_ [] [ text (t ("onboarding." ++ p.id ++ ".tagline")) ]
                ]
            ]
        , div [ class "ob-step-grid" ]
            [ div [ class "ob-guide" ]
                [ div [ class "ob-block", testid "ob-need" ]
                    [ h3 [] [ text (t "onboarding.need.title") ]
                    , ul [ class "ob-need-list" ] (List.range 1 p.needs |> List.map (\n -> li [] [ text (t ("onboarding." ++ p.id ++ ".need." ++ String.fromInt n)) ]))
                    ]
                , div [ class "ob-block", testid "ob-howto" ]
                    ([ h3 [] [ text (t "onboarding.howto.title") ]
                     , ol [ class "ob-howto-list" ] (List.range 1 p.howToSteps |> List.map (\n -> li [] [ text (t ("onboarding." ++ p.id ++ ".howto." ++ String.fromInt n)) ]))
                     ]
                        ++ (if List.isEmpty p.links then
                                []

                            else
                                [ p_ [ class "ob-links" ] (List.map (\l -> a [ href l.url, target "_blank", rel "noreferrer noopener" ] [ text (l.label ++ " ↗") ]) p.links) ]
                           )
                    )
                , aiBlock shared mode model
                ]
            , div [ class "ob-action", testid "ob-action" ]
                ((case model.phase of
                    FormPhase ->
                        (if handoff && not ctx.connected then
                            [ div [ class "ob-handoff", testid "ob-handoff" ]
                                [ p_ [] [ text (t ("onboarding." ++ p.id ++ ".handoff")) ]
                                , button [ type_ "button", class "dm-btn dm-btn-primary", onClick GoSettings, testid "ob-handoff-btn" ] [ text (t "onboarding.handoff.open") ]
                                ]
                            ]

                         else
                            []
                        )
                            ++ (if connectedAccount || (handoff && ctx.connected) then
                                    [ div [ class "ob-connected", testid "ob-connected" ]
                                        [ p_ [ class "ob-connected-line" ]
                                            [ span [ class "ob-ok" ] [ text "✓" ]
                                            , text
                                                (" "
                                                    ++ (case ctx.accountLabel of
                                                            Just l ->
                                                                tv "onboarding.connected.as" [ ( "account", l ) ]

                                                            Nothing ->
                                                                t "onboarding.connected.plain"
                                                       )
                                                )
                                            ]
                                        , div [ class "ob-row" ]
                                            (button [ type_ "button", class "dm-btn dm-btn-primary", disabled anyBusy, onClick (Connect False), testid "ob-find-btn" ]
                                                (if busyIs "connect" then
                                                    spinning (t "onboarding.connecting")

                                                 else
                                                    [ text (t "onboarding.connected.find") ]
                                                )
                                                :: (if handoff then
                                                        []

                                                    else
                                                        [ button [ type_ "button", class "ob-link", onClick UseOther, testid "ob-other-account" ] [ text (t "onboarding.connected.other") ] ]
                                                   )
                                            )
                                        ]
                                    ]

                                else
                                    []
                               )
                            ++ (if nearby then
                                    [ div [ class "ob-connected", testid "ob-nearby" ]
                                        [ p_ [ class "ob-note" ] [ text (t "onboarding.nearby.intro") ]
                                        , div [ class "ob-row" ]
                                            [ button [ type_ "button", class "dm-btn dm-btn-primary", disabled anyBusy, onClick (Connect False), testid "ob-nearby-btn" ]
                                                (if busyIs "connect" then
                                                    spinning (t "onboarding.nearby.searching")

                                                 else
                                                    [ text (t "onboarding.nearby.search") ]
                                                )
                                            ]
                                        ]
                                    ]

                                else
                                    []
                               )
                            ++ (if showForm then
                                    [ form
                                        [ class "ob-form"
                                        , preventDefaultOn "submit" (D.succeed ( Connect True, True ))
                                        , testid "ob-form"
                                        , attribute "novalidate" ""
                                        ]
                                        ((if p.canScan then
                                            [ div [ class "ob-scan" ]
                                                ([ button [ type_ "button", class "dm-btn", disabled anyBusy, onClick RunScan, testid "ob-scan-btn" ]
                                                    (if busyIs "scan" then
                                                        spinning (t "onboarding.scanning")

                                                     else
                                                        [ text (t "onboarding.scan") ]
                                                    )
                                                 ]
                                                    ++ (case model.scan of
                                                            Just [] ->
                                                                [ p_ [ class "ob-note", testid "ob-scan-none" ] [ text (t "onboarding.scan.none") ] ]

                                                            Just items ->
                                                                [ div [ class "ob-scan-found", testid "ob-scan-found" ]
                                                                    (List.map
                                                                        (\s ->
                                                                            button
                                                                                [ type_ "button"
                                                                                , class
                                                                                    ("ob-pill "
                                                                                        ++ (if Dict.get "host" model.values == Just s.host then
                                                                                                "is-on"

                                                                                            else
                                                                                                ""
                                                                                           )
                                                                                    )
                                                                                , disabled s.alreadyAdded
                                                                                , onClick (PickHost s.host)
                                                                                , testid ("ob-scan-" ++ s.host)
                                                                                ]
                                                                                [ text
                                                                                    ((s.name |> Maybe.map (\n -> n ++ " · ") |> Maybe.withDefault "")
                                                                                        ++ s.host
                                                                                        ++ (if s.alreadyAdded then
                                                                                                " · " ++ t "onboarding.found.already"

                                                                                            else
                                                                                                ""
                                                                                           )
                                                                                    )
                                                                                ]
                                                                        )
                                                                        items
                                                                    )
                                                                ]

                                                            Nothing ->
                                                                []
                                                       )
                                                )
                                            ]

                                          else
                                            []
                                         )
                                            ++ List.map (fieldInput shared model) p.fields
                                            ++ [ button [ type_ "submit", class "dm-btn dm-btn-primary ob-submit", disabled anyBusy, testid "ob-connect-btn" ]
                                                    (if busyIs "connect" then
                                                        spinning (t "onboarding.connecting")

                                                     else
                                                        [ text (t "onboarding.connect") ]
                                                    )
                                               ]
                                        )
                                    ]

                                else
                                    []
                               )

                    Found ->
                        case model.result of
                            Just res ->
                                [ foundView shared model res nearby ]

                            Nothing ->
                                []

                    Live ->
                        [ liveView shared model ]
                 )
                    ++ (case model.error of
                            Just e ->
                                [ p_ [ class "dm-error ob-error", attribute "role" "alert", testid "ob-error" ] [ text e.message ] ]

                            Nothing ->
                                []
                       )
                )
            ]
        , footer [ class "ob-step-foot" ]
            [ if model.phase == Live then
                button [ type_ "button", class "dm-btn dm-btn-primary", onClick NextClicked, testid "ob-next-btn" ] [ text ctx.nextLabel ]

              else
                button [ type_ "button", class "dm-btn", onClick SkipClicked, testid "ob-skip-btn" ] [ text (t "onboarding.skip") ]
            ]
        ]


p_ : List (Html.Attribute msg) -> List (Html msg) -> Html msg
p_ =
    Html.p


phaseName : Phase -> String
phaseName ph =
    case ph of
        FormPhase ->
            "form"

        Found ->
            "found"

        Live ->
            "live"


fieldInput : Shared -> Model -> Cat.Field -> Html Msg
fieldInput shared model f =
    let
        p =
            model.provider

        t =
            Shared.t shared

        inputId =
            "ob-" ++ p.id ++ "-" ++ f.key

        bad =
            List.member f.key model.invalid

        cls =
            "dm-input "
                ++ (if bad then
                        "ob-invalid"

                    else
                        ""
                   )

        v =
            Dict.get f.key model.values |> Maybe.withDefault ""

        ph =
            case f.placeholder of
                Just x ->
                    [ placeholder x ]

                Nothing ->
                    []

        control =
            case f.kind of
                Secret ->
                    let
                        shown =
                            Set.member f.key model.shown
                    in
                    span [ class "ob-secret" ]
                        [ input
                            ([ id inputId
                             , class cls
                             , type_
                                (if shown then
                                    "text"

                                 else
                                    "password"
                                )
                             , value v
                             , onInput (SetValue f.key)
                             , attribute "autocomplete" "off"
                             , spellcheck False
                             , testid ("ob-field-" ++ f.key)
                             ]
                                ++ ph
                            )
                            []
                        , button [ type_ "button", class "ob-secret-toggle", onClick (ToggleShown f.key) ]
                            [ text
                                (if shown then
                                    t "onboarding.secret.hide"

                                 else
                                    t "onboarding.secret.show"
                                )
                            ]
                        ]

                Select ->
                    select [ id inputId, class cls, Html.Events.on "change" (D.map (SetValue f.key) Html.Events.targetValue), testid ("ob-field-" ++ f.key) ]
                        (List.map (\o -> option [ value o, selected (o == v) ] [ text (t ("onboarding." ++ p.id ++ ".option." ++ f.key ++ "." ++ o)) ]) f.options)

                _ ->
                    input
                        ([ id inputId
                         , class cls
                         , type_
                            (if f.kind == Email then
                                "email"

                             else
                                "text"
                            )
                         , value v
                         , onInput (SetValue f.key)
                         , attribute "autocomplete" "off"
                         , spellcheck False
                         , testid ("ob-field-" ++ f.key)
                         ]
                            ++ ph
                        )
                        []
    in
    div [ class "ob-field" ]
        [ label [ for inputId ]
            (text (t ("onboarding." ++ p.id ++ ".field." ++ f.key))
                :: (if f.required then
                        []

                    else
                        [ i [] [ text (" · " ++ t "onboarding.optional") ] ]
                   )
            )
        , control
        ]


foundView : Shared -> Model -> ConnectResult -> Bool -> Html Msg
foundView shared model res nearby =
    let
        t =
            Shared.t shared

        chosen =
            chosenOf model

        anyBusy =
            model.busy /= Nothing
    in
    div [ class "ob-found", testid "ob-found" ]
        ([ p_ [ class "ob-connected-line", testid "ob-found-head" ]
            [ span [ class "ob-ok" ] [ text "✓" ]
            , text
                (" "
                    ++ (if nearby then
                            t "onboarding.nearby.found"

                        else
                            Shared.tv shared "onboarding.connected.as" [ ( "account", res.accountLabel ) ]
                       )
                )
            ]
         ]
            ++ List.map (\( code, message ) -> p_ [ class "ob-note is-warn", testid ("ob-warning-" ++ code) ] [ text message ]) res.warnings
            ++ [ if List.isEmpty res.devices then
                    p_ [ class "ob-note", testid "ob-found-none" ]
                        [ text
                            (if nearby then
                                t "onboarding.nearby.none"

                             else
                                t "onboarding.found.none"
                            )
                        ]

                 else
                    ul [ class "ob-device-list" ]
                        (List.map
                            (\d ->
                                li
                                    [ class
                                        ("ob-device "
                                            ++ (if d.alreadyAdded then
                                                    "is-added"

                                                else
                                                    ""
                                               )
                                        )
                                    , testid "ob-found-device"
                                    , attribute "data-key" d.key
                                    ]
                                    [ input [ type_ "checkbox", checked (Dict.get d.key model.picked == Just True), disabled d.alreadyAdded, onCheck (Pick d.key), attribute "aria-label" d.name, testid "ob-found-check" ] []
                                    , div [ class "ob-device-main" ]
                                        [ if d.alreadyAdded then
                                            span [ class "ob-device-name" ] [ text d.name ]

                                          else
                                            input [ class "dm-input ob-device-name-input", value (Dict.get d.key model.names |> Maybe.withDefault ""), onInput (Rename d.key), attribute "aria-label" (t "onboarding.found.name"), testid "ob-found-name" ] []
                                        , span [ class "ob-device-meta" ] [ text (List.filterMap identity [ d.model, d.detail ] |> List.filter ((/=) "") |> String.join " · ") ]
                                        ]
                                    , div [ class "ob-device-tags" ]
                                        ((if d.alreadyAdded then
                                            [ span [ class "ob-tag" ] [ text (t "onboarding.found.already") ] ]

                                          else
                                            []
                                         )
                                            ++ (case d.mode of
                                                    Just m ->
                                                        [ span [ class ("ob-tag is-" ++ m) ] [ text (t ("onboarding.found.mode." ++ m)) ] ]

                                                    Nothing ->
                                                        []
                                               )
                                            ++ (if d.online == Just False then
                                                    [ span [ class "ob-tag is-off" ] [ text (t "onboarding.found.offline") ] ]

                                                else
                                                    []
                                               )
                                        )
                                    ]
                            )
                            res.devices
                        )
               , div [ class "ob-row" ]
                    [ button [ type_ "button", class "dm-btn dm-btn-primary", disabled (anyBusy || List.isEmpty chosen), onClick AddChosen, testid "ob-add-btn" ]
                        (if model.busy == Just "add" then
                            [ Parts.spinner "Loading", text (" " ++ t "onboarding.adding") ]

                         else
                            [ text (Shared.tv shared "onboarding.add" [ ( "n", String.fromInt (List.length chosen) ) ]) ]
                        )
                    , if nearby then
                        button [ type_ "button", class "ob-link", disabled anyBusy, onClick (Connect False), testid "ob-again-btn" ]
                            (if model.busy == Just "connect" then
                                [ Parts.spinner "Loading", text (" " ++ t "onboarding.nearby.searching") ]

                             else
                                [ text (t "onboarding.nearby.again") ]
                            )

                      else
                        button [ type_ "button", class "ob-link", onClick BackToForm, testid "ob-back-btn" ] [ text (t "onboarding.back") ]
                    ]
               ]
        )


liveView : Shared -> Model -> Html Msg
liveView shared model =
    let
        t =
            Shared.t shared

        statusLine s =
            case s of
                Nothing ->
                    []

                Just st ->
                    if st.state == "live" && st.summary /= Nothing then
                        [ span [ class "ob-live-summary" ] [ text (Maybe.withDefault "" st.summary) ] ]

                    else if (st.state == "failed" || st.state == "retrying") && st.error /= Nothing then
                        [ span [ class "ob-live-error" ] [ text (Maybe.withDefault "" st.error) ] ]

                    else if st.state == "waiting" || st.state == "starting" then
                        [ span [ class "ob-live-wait" ] [ text (Shared.tv shared "onboarding.live.expect" [ ( "seconds", String.fromInt st.expectedSeconds ) ]) ] ]

                    else
                        []
    in
    div [ class "ob-live", testid "ob-live" ]
        [ h3 []
            [ text
                (if model.byAi then
                    t "onboarding.live.byAi"

                 else
                    t "onboarding.live.title"
                )
            ]
        , ul [ class "ob-device-list" ]
            (List.map
                (\d ->
                    let
                        s =
                            Dict.get d.id model.statuses

                        state =
                            s |> Maybe.map .state |> Maybe.withDefault "pending"
                    in
                    li [ class "ob-device", testid "ob-live-device", attribute "data-device-id" d.id, attribute "data-state" state ]
                        [ div [ class "ob-device-main" ]
                            [ span [ class "ob-device-name" ] [ text d.name ]
                            , span [ class "ob-device-meta" ] (statusLine s)
                            ]
                        , Parts.stateChip shared state
                        ]
                )
                model.added
                ++ List.map
                    (\f ->
                        li [ class "ob-device is-failed", testid "ob-add-failed" ]
                            [ div [ class "ob-device-main" ]
                                [ span [ class "ob-device-name" ] [ text f.name ]
                                , span [ class "ob-device-meta ob-live-error" ] [ text (Maybe.withDefault (t "onboarding.error.failed") f.error) ]
                                ]
                            , Parts.stateChip shared "failed"
                            ]
                    )
                    model.failures
            )
        ]


aiBlock : Shared -> PromptMode -> Model -> Html Msg
aiBlock shared mode model =
    let
        t =
            Shared.t shared

        p =
            model.provider

        text_ =
            prompt shared model
    in
    div
        [ class "ob-block ob-ai"
        , testid "ob-ai"
        , attribute "data-mode"
            (if mode == Api then
                "api"

             else
                "guide"
            )
        ]
        ([ h3 [] [ span [ attribute "aria-hidden" "true" ] [ text "✨" ], text (" " ++ t "onboarding.ai.title") ]
         , p_ []
            [ text
                (if mode == Api then
                    Shared.tv shared "onboarding.ai.body" [ ( "brand", p.brand ) ]

                 else
                    t "onboarding.ai.bodyGuide"
                )
            ]
         , div [ class "ob-ai-actions" ]
            [ button [ type_ "button", class "dm-btn ob-ai-copy", onClick CopyPrompt, testid "ob-ai-copy" ]
                [ text
                    (if model.copied == Just True then
                        "✓ " ++ t "onboarding.ai.copied"

                     else
                        t "onboarding.ai.copy"
                    )
                ]
            , button [ type_ "button", class "ob-link", onClick TogglePrompt, testid "ob-ai-toggle", attribute "aria-expanded" (boolStr model.promptOpen) ]
                [ text
                    (if model.promptOpen then
                        t "onboarding.ai.hide"

                     else
                        t "onboarding.ai.show"
                    )
                ]
            ]
         ]
            ++ (if model.copied == Just False then
                    [ p_ [ class "ob-note is-warn", testid "ob-ai-copy-failed" ] [ text (t "onboarding.ai.copyFailed") ] ]

                else
                    []
               )
            ++ (if model.promptOpen then
                    [ pre [ class "ob-ai-prompt", testid "ob-ai-prompt", tabindex 0 ] [ text text_ ] ]

                else
                    []
               )
            ++ (if model.aiWaiting then
                    [ p_ [ class "ob-ai-waiting", testid "ob-ai-waiting" ] [ Parts.spinner "Loading", text (" " ++ t "onboarding.ai.waiting") ] ]

                else
                    []
               )
            ++ (if mode == Api then
                    [ p_ [ class "ob-note" ] [ text (Shared.tv shared "onboarding.ai.reach" [ ( "origin", origin shared ) ]) ] ]

                else
                    []
               )
        )


boolStr : Bool -> String
boolStr b =
    if b then
        "true"

    else
        "false"
