module Pages.AddDevice exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| /devices/add: pick the brands you have, then one step per brand, then a
summary (React onboarding/AddDeviceWizard.tsx, PickBrandsStep.tsx, DoneStep.tsx).
`?providers=felicity,tuya` jumps straight to those steps.
-}

import Api
import Dict exposing (Dict)
import Html exposing (Html, b, button, div, footer, h1, h2, h3, i, li, p, section, span, text, ul)
import Html.Attributes exposing (attribute, class, disabled, title, type_)
import Html.Events exposing (onClick)
import Http
import Json.Decode as D
import Pages.Onboarding.Catalogue as Cat
import Pages.Onboarding.Parts as Parts
import Pages.Onboarding.Step as Step
import Ports
import Process
import Shared exposing (Effect(..), Event, Shared, testid)
import Task


path : String
path =
    "/devices/add"


type alias ProviderState =
    { available : Bool
    , unavailableReason : Maybe String
    , connected : Bool
    , accountLabel : Maybe String
    , deviceCount : Int
    }


type alias Providers =
    { demo : Bool, authRequired : Bool, states : Dict String ProviderState }


type Phase
    = Pick
    | Steps
    | Done


type Outcome
    = Skipped
    | Finished (List Step.Added)


type alias Model =
    { data : Maybe Providers
    , loadError : Bool
    , selected : List String
    , phase : Phase
    , index : Int
    , outcomes : Dict String Outcome
    , step : Maybe Step.Model
    , doneStatuses : Dict String Step.DeviceStatus
    , doneGen : Int
    }


type Msg
    = Loaded (Result Http.Error Providers)
    | Retry
    | Toggle String
    | Continue
    | StepMsg Step.Msg
    | Restart
    | Close
    | Manual
    | OpenDashboard
    | DoneStatuses Int (Result Http.Error (List Step.DeviceStatus))
    | DonePoll Int


providersDecoder : D.Decoder Providers
providersDecoder =
    D.map3 Providers
        (D.oneOf [ D.field "demo" D.bool, D.succeed False ])
        (D.oneOf [ D.field "authRequired" D.bool, D.succeed False ])
        (D.field "providers"
            (D.list
                (D.map2 Tuple.pair
                    (D.field "id" D.string)
                    (D.map5 ProviderState
                        (D.oneOf [ D.field "available" D.bool, D.succeed False ])
                        (D.oneOf [ D.field "unavailableReason" (D.nullable D.string), D.succeed Nothing ])
                        (D.oneOf [ D.field "connected" D.bool, D.succeed False ])
                        (D.oneOf [ D.field "accountLabel" (D.nullable D.string), D.succeed Nothing ])
                        (D.oneOf [ D.field "deviceCount" D.int, D.succeed 0 ])
                    )
                )
                |> D.map Dict.fromList
            )
        )


loadProviders : Cmd Msg
loadProviders =
    Api.getJson "/api/onboarding/providers" providersDecoder Loaded


providersFromUrl : Shared -> List String
providersFromUrl shared =
    shared.url.query
        |> Maybe.withDefault ""
        |> String.split "&"
        |> List.filterMap
            (\kv ->
                case String.split "=" kv of
                    [ "providers", v ] ->
                        Just (String.split "," (String.replace "%2C" "," v) |> List.map String.trim)

                    _ ->
                        Nothing
            )
        |> List.concat
        |> Cat.ordered


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        fromUrl =
            providersFromUrl shared
    in
    ( { data = Nothing
      , loadError = False
      , selected = fromUrl
      , phase =
            if List.isEmpty fromUrl then
                Pick

            else
                Steps
      , index = 0
      , outcomes = Dict.empty
      , step = Nothing
      , doneStatuses = Dict.empty
      , doneGen = 0
      }
    , Cmd.batch [ loadProviders, Ports.scrollToTop () ]
    )


{-| The address follows the chosen brands, so it can be shared.
-}
syncUrl : Shared -> Model -> List Effect
syncUrl shared model =
    let
        url =
            if model.phase == Pick || List.isEmpty model.selected then
                path

            else
                path ++ "?providers=" ++ String.join "," model.selected

        current =
            shared.url.path
                ++ (case shared.url.query of
                        Just q ->
                            "?" ++ q

                        Nothing ->
                            ""
                   )
    in
    if current /= url then
        [ ReplaceUrl url ]

    else
        []


{-| Opens the step for the current index (a fresh one per brand).
-}
enterStep : Model -> Model
enterStep model =
    case ( model.phase, model.data ) of
        ( Steps, Just d ) ->
            case List.drop model.index model.selected |> List.head |> Maybe.andThen Cat.find of
                Just p ->
                    { model | step = Just (Step.init d.authRequired p) }

                Nothing ->
                    { model | step = Nothing }

        _ ->
            { model | step = Nothing }


allDone : Model -> List Step.Added
allDone model =
    model.selected
        |> List.concatMap
            (\id ->
                case Dict.get id model.outcomes of
                    Just (Finished ds) ->
                        ds

                    _ ->
                        []
            )


pollDone : Model -> ( Model, Cmd Msg )
pollDone model =
    let
        gen =
            model.doneGen + 1

        ids =
            List.map .id (allDone model)
    in
    ( { model | doneGen = gen }
    , if List.isEmpty ids then
        Cmd.none

      else
        Step.pollStatuses ids (DoneStatuses gen)
    )


advance : Shared -> String -> Outcome -> Model -> ( Model, Cmd Msg, List Effect )
advance shared id outcome model =
    let
        m1 =
            { model | outcomes = Dict.insert id outcome model.outcomes }
    in
    if model.index + 1 < List.length model.selected then
        let
            m2 =
                enterStep { m1 | index = model.index + 1 }
        in
        ( m2, Ports.scrollToTop (), syncUrl shared m2 )

    else
        let
            ( m2, c ) =
                pollDone { m1 | phase = Done, step = Nothing }
        in
        ( m2, Cmd.batch [ c, Ports.scrollToTop () ], syncUrl shared m2 )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        Loaded (Ok d) ->
            let
                first =
                    model.data == Nothing

                m1 =
                    { model | data = Just d, loadError = False }

                m2 =
                    if first then
                        enterStep m1

                    else
                        m1
            in
            ( m2
            , Cmd.none
            , if first then
                syncUrl shared m2

              else
                []
            )

        Loaded (Err _) ->
            ( { model | loadError = model.data == Nothing }, Cmd.none, [] )

        Retry ->
            ( model, loadProviders, [] )

        Toggle id ->
            let
                m2 =
                    { model
                        | selected =
                            if List.member id model.selected then
                                List.filter ((/=) id) model.selected

                            else
                                Cat.ordered (id :: model.selected)
                    }
            in
            ( m2, Cmd.none, syncUrl shared m2 )

        Continue ->
            let
                m2 =
                    enterStep { model | index = 0, phase = Steps }
            in
            ( m2, Ports.scrollToTop (), syncUrl shared m2 )

        StepMsg sm ->
            case model.step of
                Just st ->
                    let
                        ( st2, c, outs ) =
                            Step.update shared sm st

                        m1 =
                            { model | step = Just st2 }

                        id =
                            st.provider.id
                    in
                    List.foldl
                        (\out ( m, cmd, effs ) ->
                            case out of
                                Step.Next added ->
                                    let
                                        ( m3, c3, e3 ) =
                                            advance shared id (Finished added) m
                                    in
                                    ( m3, Cmd.batch [ cmd, c3 ], effs ++ e3 )

                                Step.Skip ->
                                    let
                                        ( m3, c3, e3 ) =
                                            advance shared id Skipped m
                                    in
                                    ( m3, Cmd.batch [ cmd, c3 ], effs ++ e3 )

                                Step.Changed ->
                                    ( m, Cmd.batch [ cmd, loadProviders ], effs ++ [ ReloadDevices ] )

                                Step.Navigate to ->
                                    ( m, cmd, effs ++ [ NavigateTo to ] )
                        )
                        ( m1, Cmd.map StepMsg c, [] )
                        outs

                Nothing ->
                    ( model, Cmd.none, [] )

        Restart ->
            let
                m2 =
                    { model | selected = [], outcomes = Dict.empty, index = 0, phase = Pick, step = Nothing, doneStatuses = Dict.empty, doneGen = model.doneGen + 1 }
            in
            ( m2, Cmd.batch [ loadProviders, Ports.scrollToTop () ], syncUrl shared m2 )

        Close ->
            ( model, Cmd.none, [ NavigateTo "/devices" ] )

        Manual ->
            ( model, Cmd.none, [ NavigateTo "/devices?manual=1" ] )

        OpenDashboard ->
            ( model, Cmd.none, [ NavigateTo "/" ] )

        DoneStatuses gen result ->
            if gen /= model.doneGen then
                ( model, Cmd.none, [] )

            else
                case result of
                    Ok list ->
                        let
                            settled =
                                List.length list >= List.length (allDone model) && List.all (\s -> Step.isSettled (Just s)) list
                        in
                        ( { model | doneStatuses = list |> List.map (\s -> ( s.id, s )) |> Dict.fromList }
                        , if settled then
                            Cmd.none

                          else
                            Process.sleep 3000 |> Task.perform (\_ -> DonePoll gen)
                        , []
                        )

                    Err _ ->
                        ( model, Process.sleep 3000 |> Task.perform (\_ -> DonePoll gen), [] )

        DonePoll gen ->
            if gen /= model.doneGen || model.phase /= Done then
                ( model, Cmd.none, [] )

            else
                ( model, Step.pollStatuses (List.map .id (allDone model)) (DoneStatuses gen), [] )


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    case model.step of
        Just st ->
            Sub.map StepMsg (Step.subscriptions st)

        Nothing ->
            Sub.none



-- VIEW


brandOf : String -> String
brandOf id =
    Cat.find id |> Maybe.map .brand |> Maybe.withDefault id


view : Shared -> Model -> Html Msg
view shared model =
    let
        t =
            Shared.t shared

        stepperItems =
            List.indexedMap
                (\idx id ->
                    { id = id
                    , label = brandOf id
                    , state =
                        case Dict.get id model.outcomes of
                            Just Skipped ->
                                "skipped"

                            Just (Finished _) ->
                                "done"

                            Nothing ->
                                if model.phase == Steps && idx == model.index then
                                    "current"

                                else
                                    "todo"
                    }
                )
                model.selected
                ++ [ { id = "done"
                     , label = t "onboarding.stepper.done"
                     , state =
                        if model.phase == Done then
                            "current"

                        else
                            "todo"
                     }
                   ]

        phaseName =
            case model.phase of
                Pick ->
                    "pick"

                Steps ->
                    "steps"

                Done ->
                    "done"
    in
    div [ class "ob-root", testid "add-device-wizard", attribute "data-phase" phaseName ]
        (List.concat
            [ [ Html.header [ class "ob-top" ]
                    [ div []
                        (h1 [] [ text (t "onboarding.title") ]
                            :: (case model.data of
                                    Just d ->
                                        if d.demo then
                                            [ p [ class "ob-demo-note", testid "ob-demo-note" ] [ text (t "onboarding.demo.note") ] ]

                                        else
                                            []

                                    Nothing ->
                                        []
                               )
                        )
                    , button [ type_ "button", class "dm-btn", onClick Close, testid "ob-close-btn" ] [ text (t "onboarding.close") ]
                    ]
              ]
            , if model.phase /= Pick then
                [ Parts.stepper stepperItems ]

              else
                []
            , case ( model.data, model.loadError ) of
                ( Nothing, False ) ->
                    [ p [ class "ob-loading", testid "ob-loading" ] [ Parts.spinner "Loading", text (" " ++ t "onboarding.loading") ] ]

                ( Nothing, True ) ->
                    [ div [ class "dm-error", attribute "role" "alert", testid "ob-load-error" ]
                        [ text (t "onboarding.loadError" ++ " ")
                        , button [ type_ "button", class "ob-link", onClick Retry ] [ text (t "onboarding.retry") ]
                        ]
                    ]

                ( Just d, _ ) ->
                    case model.phase of
                        Pick ->
                            [ pickView shared d model ]

                        Steps ->
                            case model.step of
                                Just st ->
                                    let
                                        state =
                                            Dict.get st.provider.id d.states

                                        next =
                                            List.drop (model.index + 1) model.selected |> List.head
                                    in
                                    [ Html.map StepMsg
                                        (Step.view shared
                                            { connected = state |> Maybe.map .connected |> Maybe.withDefault False
                                            , accountLabel = state |> Maybe.andThen .accountLabel
                                            , nextLabel =
                                                case next of
                                                    Just n ->
                                                        Shared.tv shared "onboarding.next" [ ( "brand", brandOf n ) ]

                                                    Nothing ->
                                                        t "onboarding.finish"
                                            }
                                            st
                                        )
                                    ]

                                Nothing ->
                                    []

                        Done ->
                            [ doneView shared model ]
            ]
        )


pickView : Shared -> Providers -> Model -> Html Msg
pickView shared d model =
    let
        t =
            Shared.t shared

        anyAvailable =
            List.any (\p -> Dict.get p.id d.states |> Maybe.map .available |> Maybe.withDefault False) Cat.all

        n =
            List.length model.selected
    in
    section [ class "ob-pick", testid "ob-pick" ]
        ([ h2 [] [ text (t "onboarding.pick.title") ]
         , p [ class "ob-sub" ] [ text (t "onboarding.pick.subtitle") ]
         ]
            ++ (if anyAvailable then
                    []

                else
                    [ p [ class "ob-note is-warn", testid "ob-pick-none" ] [ text (t "onboarding.pick.none") ] ]
               )
            ++ List.map
                (\group ->
                    div [ class "ob-group" ]
                        [ h3 [] [ text (t ("onboarding.group." ++ group)) ]
                        , div [ class "ob-tiles" ]
                            (Cat.all
                                |> List.filter (\p -> p.group == group)
                                |> List.map
                                    (\p ->
                                        let
                                            state =
                                                Dict.get p.id d.states

                                            on =
                                                List.member p.id model.selected

                                            available =
                                                state |> Maybe.map .available |> Maybe.withDefault False

                                            count =
                                                state |> Maybe.map .deviceCount |> Maybe.withDefault 0
                                        in
                                        button
                                            ([ type_ "button"
                                             , class
                                                ("ob-tile "
                                                    ++ (if on then
                                                            "is-on"

                                                        else
                                                            ""
                                                       )
                                                )
                                             , attribute "aria-pressed"
                                                (if on then
                                                    "true"

                                                 else
                                                    "false"
                                                )
                                             , disabled (not available)
                                             , onClick (Toggle p.id)
                                             , testid ("ob-tile-" ++ p.id)
                                             ]
                                                ++ (if available then
                                                        []

                                                    else
                                                        [ title (state |> Maybe.andThen .unavailableReason |> Maybe.withDefault (t "onboarding.pick.unavailable")) ]
                                                   )
                                            )
                                            ([ span [ class "ob-tile-check", attribute "aria-hidden" "true" ]
                                                [ text
                                                    (if on then
                                                        "✓"

                                                     else
                                                        ""
                                                    )
                                                ]
                                             , Parts.brandMark p.id p.brand "md"
                                             , span [ class "ob-tile-name" ] [ text p.brand ]
                                             , span [ class "ob-tile-tag" ] [ text (t ("onboarding." ++ p.id ++ ".tagline")) ]
                                             ]
                                                ++ (if available && count > 0 then
                                                        [ span [ class "ob-tile-count", testid ("ob-tile-count-" ++ p.id) ] [ text ("✓ " ++ Shared.tv shared "onboarding.pick.added" [ ( "n", String.fromInt count ) ]) ] ]

                                                    else
                                                        []
                                                   )
                                                ++ (if not available then
                                                        [ span [ class "ob-tile-count is-off" ] [ text (t "onboarding.pick.unavailable") ] ]

                                                    else
                                                        []
                                                   )
                                            )
                                    )
                            )
                        ]
                )
                Cat.groups
            ++ [ footer [ class "ob-step-foot is-split" ]
                    [ button [ type_ "button", class "ob-link", onClick Manual, testid "ob-manual-link" ] [ text (t "onboarding.pick.manual") ]
                    , button [ type_ "button", class "dm-btn dm-btn-primary", disabled (n == 0), onClick Continue, testid "ob-continue-btn" ]
                        [ text
                            (if n == 0 then
                                t "onboarding.pick.continueNone"

                             else
                                Shared.tv shared "onboarding.pick.continue" [ ( "n", String.fromInt n ) ]
                            )
                        ]
                    ]
               ]
        )


doneView : Shared -> Model -> Html Msg
doneView shared model =
    let
        t =
            Shared.t shared

        all =
            allDone model
    in
    section [ class "ob-done", testid "ob-done" ]
        [ div [ class "ob-done-badge", attribute "aria-hidden" "true" ] [ text "✓" ]
        , h2 [] [ text (t "onboarding.done.title") ]
        , p [ class "ob-sub", testid "ob-done-summary" ]
            [ text
                (if List.isEmpty all then
                    t "onboarding.done.none"

                 else
                    Shared.tv shared "onboarding.done.subtitle" [ ( "n", String.fromInt (List.length all) ) ]
                )
            ]
        , ul [ class "ob-done-list" ]
            (List.map
                (\id ->
                    let
                        devices =
                            case Dict.get id model.outcomes of
                                Just (Finished ds) ->
                                    ds

                                _ ->
                                    []
                    in
                    li [ testid ("ob-done-" ++ id) ]
                        [ Parts.brandMark id (brandOf id) "sm"
                        , div [ class "ob-done-devices" ]
                            (if List.isEmpty devices then
                                [ span [ class "ob-done-skipped" ] [ text (brandOf id ++ " · " ++ t "onboarding.done.skipped") ] ]

                             else
                                List.map
                                    (\dv ->
                                        let
                                            st =
                                                Dict.get dv.id model.doneStatuses
                                        in
                                        span [ class "ob-done-device" ]
                                            (b [] [ text dv.name ]
                                                :: (case st |> Maybe.andThen .summary of
                                                        Just s ->
                                                            [ i [] [ text s ] ]

                                                        Nothing ->
                                                            []
                                                   )
                                                ++ [ Parts.stateChip shared (st |> Maybe.map .state |> Maybe.withDefault "pending") ]
                                            )
                                    )
                                    devices
                            )
                        ]
                )
                model.selected
            )
        , footer [ class "ob-step-foot is-center" ]
            [ button [ type_ "button", class "dm-btn", onClick Restart, testid "ob-add-more-btn" ] [ text (t "onboarding.done.more") ]
            , button [ type_ "button", class "dm-btn dm-btn-primary", onClick OpenDashboard, testid "ob-open-dashboard-btn" ] [ text (t "onboarding.done.open") ]
            ]
        ]
