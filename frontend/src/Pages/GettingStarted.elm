module Pages.GettingStarted exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Getting started: connect your own devices, or look around a simulated home
first (React onboarding/GettingStarted.tsx). A new installation lands here.
The demo never touches the real installation: the server runs the simulated
home separately and only this browser (demo cookie) is pointed at it.
-}

import Api
import Html exposing (Html, button, div, h1, h2, header, p, section, span, text)
import Html.Attributes exposing (attribute, class, classList, disabled, type_)
import Html.Events exposing (onClick)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Onboarding.Catalogue as Cat
import Pages.Onboarding.Parts as Parts
import Shared exposing (Effect(..), Event, Shared, testid)


type alias Session =
    { available : Bool, active : Bool }


type Busy
    = Starting
    | Restarting
    | Exiting


type alias Model =
    { session : Maybe Session
    , busy : Maybe Busy
    , error : Bool
    }


type Msg
    = SessionLoaded (Result Http.Error Session)
    | Connect
    | Start
    | StartOver
    | Exit
    | Started (Result Http.Error ())
    | ServerReset (Result Http.Error ())
    | Exited (Result Http.Error ())


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { session = Nothing, busy = Nothing, error = False }
    , Api.getJson "/api/demo-session"
        (D.map2 Session
            (D.oneOf [ D.field "available" D.bool, D.succeed False ])
            (D.oneOf [ D.field "active" D.bool, D.succeed False ])
        )
        SessionLoaded
    )


startDemo : Cmd Msg
startDemo =
    Api.sendJson "POST" "/api/demo-session/start" (E.object [ ( "fresh", E.bool True ) ]) (D.succeed ()) Started


isActive : Shared -> Model -> Bool
isActive shared model =
    model.session |> Maybe.map .active |> Maybe.withDefault shared.demoSession


demoServer : Shared -> Model -> Bool
demoServer shared model =
    shared.demoMode && not (isActive shared model)


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        SessionLoaded (Ok s) ->
            ( { model | session = Just s }, Cmd.none, [] )

        SessionLoaded (Err _) ->
            ( { model | session = Just { available = False, active = False } }, Cmd.none, [] )

        Connect ->
            ( model, Cmd.none, [ NavigateTo "/devices/add" ] )

        Start ->
            ( { model | busy = Just Starting, error = False }, startDemo, [] )

        StartOver ->
            if demoServer shared model then
                ( { model | busy = Just Restarting, error = False }
                , Api.sendJson "POST" "/api/demo/reset" (E.object []) (D.succeed ()) ServerReset
                , []
                )

            else
                ( { model | busy = Just Restarting, error = False }, startDemo, [] )

        Exit ->
            ( { model | busy = Just Exiting, error = False }
            , Api.sendJson "POST" "/api/demo-session/stop" (E.object []) (D.succeed ()) Exited
            , []
            )

        Started (Ok ()) ->
            ( model, Cmd.none, [ LoadUrl "/devices/add" ] )

        ServerReset (Ok ()) ->
            ( model, Cmd.none, [ LoadUrl "/devices/add" ] )

        Started (Err _) ->
            ( { model | busy = Nothing, error = True }, Cmd.none, [] )

        ServerReset (Err _) ->
            ( { model | busy = Nothing, error = True }, Cmd.none, [] )

        Exited _ ->
            ( model, Cmd.none, [ LoadUrl "/" ] )


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.none


isUserDevice : Api.Device -> Bool
isUserDevice d =
    d.kind /= "virtual" && d.kind /= "server"


view : Shared -> Model -> Html Msg
view shared model =
    let
        t =
            Shared.t shared

        active =
            isActive shared model

        inDemo =
            active || demoServer shared model

        deviceCount =
            List.length (List.filter isUserDevice shared.devices)

        fresh =
            deviceCount == 0

        -- Nothing added yet: the demo is the easiest first step, so it leads.
        featureDemo =
            fresh && not inDemo

        busy =
            model.busy /= Nothing

        starting label =
            [ Parts.spinner "Loading", text (" " ++ t "onboarding.gs.demo.starting") ]
    in
    div
        [ class "ob-gs"
        , testid "getting-started"
        , attribute "data-demo"
            (if inDemo then
                "on"

             else
                "off"
            )
        ]
        ([ header [ class "ob-gs-hero" ]
            [ div [ class "ob-welcome-sun", attribute "aria-hidden" "true" ] []
            , h1 []
                [ text
                    (if fresh then
                        t "onboarding.welcome.title"

                     else
                        t "onboarding.gs.title"
                    )
                ]
            , p []
                [ text
                    (if fresh then
                        t "onboarding.welcome.subtitle"

                     else
                        t "onboarding.gs.subtitle"
                    )
                ]
            ]
         ]
            ++ (if inDemo then
                    [ p [ class "ob-gs-banner", testid "gs-demo-banner" ]
                        [ text
                            (if active then
                                t "onboarding.gs.demo.active"

                             else
                                t "onboarding.gs.demo.server"
                            )
                        ]
                    ]

                else
                    []
               )
            ++ [ div [ class "ob-gs-cards" ]
                    [ section [ class "ob-gs-card", testid "gs-connect-card" ]
                        ([ h2 [] [ text (t "onboarding.gs.connect.title") ]
                         , p [] [ text (t "onboarding.gs.connect.body") ]
                         ]
                            ++ (if fresh then
                                    []

                                else
                                    [ p [ class "ob-note", testid "gs-device-count" ] [ text (Shared.tv shared "onboarding.gs.connect.count" [ ( "n", String.fromInt deviceCount ) ]) ] ]
                               )
                            ++ [ button
                                    [ type_ "button"
                                    , class
                                        (if featureDemo then
                                            "dm-btn ob-gs-cta"

                                         else
                                            "dm-btn dm-btn-primary ob-gs-cta"
                                        )
                                    , onClick Connect
                                    , testid "gs-connect-btn"
                                    ]
                                    [ text
                                        (if fresh then
                                            t "onboarding.welcome.cta"

                                         else
                                            t "onboarding.gs.connect.cta"
                                        )
                                    ]
                               ]
                        )
                    , section
                        ([ class
                            ("ob-gs-card is-demo "
                                ++ (if inDemo then
                                        "is-on"

                                    else
                                        ""
                                   )
                            )
                        , classList [ ( "is-featured", featureDemo ) ]
                        , testid "gs-demo-card"
                        ]
                            ++ (if featureDemo then
                                    [ attribute "data-featured" "true" ]

                                else
                                    []
                               )
                        )
                        ((if featureDemo then
                            [ span [ class "ob-gs-badge", testid "gs-demo-recommended" ] [ text (t "onboarding.gs.demo.recommended") ] ]

                          else
                            []
                         )
                            ++ [ h2 [] [ text (t "onboarding.gs.demo.title") ]
                         , p [] [ text (t "onboarding.gs.demo.body") ]
                         , p [ class "ob-note" ] [ text (t "onboarding.gs.demo.safe") ]
                         ]
                            ++ (case ( inDemo, model.session ) of
                                    ( False, Just s ) ->
                                        if s.available then
                                            [ button
                                                [ type_ "button"
                                                , class
                                                    (if featureDemo then
                                                        "dm-btn dm-btn-primary ob-gs-cta-featured ob-gs-cta"

                                                     else
                                                        "dm-btn ob-gs-cta"
                                                    )
                                                , disabled busy
                                                , onClick Start
                                                , testid "gs-demo-start-btn"
                                                ]
                                                (if model.busy == Just Starting then
                                                    starting ()

                                                 else
                                                    [ text (t "onboarding.gs.demo.start") ]
                                                )
                                            ]

                                        else
                                            [ p [ class "ob-note", testid "gs-demo-unavailable" ] [ text (t "onboarding.gs.demo.unavailable") ] ]

                                    _ ->
                                        []
                               )
                            ++ (if inDemo then
                                    [ div [ class "ob-row" ]
                                        (button [ type_ "button", class "dm-btn ob-gs-cta", disabled busy, onClick StartOver, testid "gs-demo-restart-btn" ]
                                            (if model.busy == Just Restarting then
                                                starting ()

                                             else
                                                [ text (t "onboarding.gs.demo.restart") ]
                                            )
                                            :: (if active then
                                                    [ button [ type_ "button", class "dm-btn ob-gs-cta", disabled busy, onClick Exit, testid "gs-demo-exit-btn" ] [ text (t "onboarding.gs.demo.exit") ] ]

                                                else
                                                    []
                                               )
                                        )
                                    ]

                                else
                                    []
                               )
                            ++ (if model.error then
                                    [ p [ class "dm-error", attribute "role" "alert", testid "gs-demo-error" ] [ text (t "onboarding.gs.demo.error") ] ]

                                else
                                    []
                               )
                        )
                    ]
               , p [ class "ob-welcome-hint" ] [ text (t "onboarding.gs.works") ]
               , div [ class "ob-welcome-brands" ]
                    (Cat.all |> List.filter (\pr -> pr.id /= "label_printer") |> List.map (\pr -> Parts.brandMark pr.id pr.brand "sm"))
               ]
        )
