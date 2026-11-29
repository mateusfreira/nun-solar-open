module Pages.Rules exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Automation rules: WHEN → DO cards, the rule editor, force-trigger.
-}

import Api
import Html exposing (Html, button, div, p, span, strong, text)
import Html.Attributes exposing (class, style)
import Html.Events exposing (onClick)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Rules.Card as Card exposing (css)
import Pages.Rules.Form as Form
import Pages.Rules.Types as T exposing (Rule)
import Ports
import Process
import Shared exposing (Effect, Event, Shared, testid)
import Task


type alias Model =
    { rules : List Rule
    , form : Maybe Form.Model
    , error : String
    , toast : Maybe ( Bool, String )
    , toastSeq : Int
    }


type Msg
    = Loaded (Result Http.Error (List Rule))
    | Toggle Rule
    | Toggled String (Result Http.Error Rule)
    | AskDelete Rule
    | AskTrigger Rule
    | Confirmed ( String, Bool )
    | Deleted String (Result Http.Error ())
    | Triggered String (Result Http.Error T.TriggerResult)
    | OpenNew
    | OpenEdit Rule
    | BackToList
    | FormMsg Form.Msg
    | DismissToast
    | ToastTimeout Int


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { rules = [], form = Nothing, error = "", toast = Nothing, toastSeq = 0 }, loadRules )


loadRules : Cmd Msg
loadRules =
    Api.getJson "/api/rules" (D.list T.ruleDecoder) Loaded


showToast : ( Bool, String ) -> Model -> ( Model, Cmd Msg )
showToast t model =
    let
        seq =
            model.toastSeq + 1
    in
    ( { model | toast = Just t, toastSeq = seq }, Process.sleep 6000 |> Task.perform (\_ -> ToastTimeout seq) )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        Loaded (Ok rules) ->
            ( { model | rules = rules }, Cmd.none, [] )

        Loaded (Err _) ->
            ( model, Cmd.none, [] )

        Toggle rule ->
            ( model
            , Api.sendJson "PUT" ("/api/rules/" ++ rule.id) (E.object [ ( "enabled", E.bool (not rule.enabled) ) ]) T.ruleDecoder (Toggled rule.id)
            , []
            )

        Toggled id (Ok updated) ->
            ( { model
                | rules =
                    List.map
                        (\r ->
                            if r.id == id then
                                updated

                            else
                                r
                        )
                        model.rules
              }
            , Cmd.none
            , []
            )

        Toggled _ (Err _) ->
            ( model, Cmd.none, [] )

        AskDelete rule ->
            ( model, Ports.confirmDialog ( "rules-delete:" ++ rule.id, "Delete this rule?" ), [] )

        AskTrigger rule ->
            ( model
            , Ports.confirmDialog
                ( "rules-trigger:" ++ rule.id
                , "Force-trigger \"" ++ rule.name ++ "\"? This will execute the rule's actions now, bypassing the condition check."
                )
            , []
            )

        Confirmed ( key, ok ) ->
            if not ok then
                ( model, Cmd.none, [] )

            else if String.startsWith "rules-delete:" key then
                let
                    id =
                        String.dropLeft 13 key
                in
                ( model, Api.request "DELETE" ("/api/rules/" ++ id) Http.emptyBody (D.succeed ()) (Deleted id), [] )

            else if String.startsWith "rules-trigger:" key then
                let
                    id =
                        String.dropLeft 14 key
                in
                ( model, Api.request "POST" ("/api/rules/" ++ id ++ "/trigger") Http.emptyBody T.triggerDecoder (Triggered id), [] )

            else
                ( model, Cmd.none, [] )

        Deleted id (Ok ()) ->
            ( { model | rules = List.filter (\r -> r.id /= id) model.rules }, Cmd.none, [] )

        Deleted _ (Err e) ->
            ( { model | error = nonEmpty (Api.errorMessage e) "Failed to delete" }, Cmd.none, [] )

        Triggered id result ->
            let
                name =
                    model.rules |> List.filter (\r -> r.id == id) |> List.head |> Maybe.map .name |> Maybe.withDefault id

                t =
                    case result of
                        Ok r ->
                            T.triggerToast name r

                        Err e ->
                            ( False, "Failed to trigger rule: " ++ Api.errorMessage e )

                ( m, cmd ) =
                    showToast t model
            in
            ( m, cmd, [] )

        OpenNew ->
            let
                ( f, cmd ) =
                    Form.init Nothing
            in
            ( { model | form = Just f, error = "" }, Cmd.map FormMsg cmd, [] )

        OpenEdit rule ->
            let
                ( f, cmd ) =
                    Form.init (Just rule)
            in
            ( { model | form = Just f, error = "" }, Cmd.map FormMsg cmd, [] )

        BackToList ->
            ( { model | form = Nothing }, Cmd.none, [] )

        FormMsg fm ->
            case model.form of
                Just f ->
                    let
                        ( f2, cmd, outcome ) =
                            Form.update shared.devices fm f
                    in
                    case outcome of
                        Form.Stay ->
                            ( { model | form = Just f2 }, Cmd.map FormMsg cmd, [] )

                        Form.Done ->
                            ( { model | form = Nothing }, Cmd.batch [ Cmd.map FormMsg cmd, loadRules ], [] )

                        Form.Cancelled ->
                            ( { model | form = Nothing }, Cmd.none, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        DismissToast ->
            ( { model | toast = Nothing }, Cmd.none, [] )

        ToastTimeout seq ->
            if seq == model.toastSeq then
                ( { model | toast = Nothing }, Cmd.none, [] )

            else
                ( model, Cmd.none, [] )


nonEmpty : String -> String -> String
nonEmpty s d =
    if s == "" then
        d

    else
        s


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Ports.confirmAnswer Confirmed


view : Shared -> Model -> Html Msg
view shared model =
    div [ class "rules-section", testid "rules-section" ]
        [ div [ class "dm-header" ]
            [ span [ class "card-title" ] [ text ("Automation Rules (" ++ String.fromInt (List.length model.rules) ++ ")") ]
            , case model.form of
                Nothing ->
                    button [ class "dm-btn dm-btn-primary", testid "rule-new-btn", onClick OpenNew ] [ text "+ New Rule" ]

                Just _ ->
                    button [ class "dm-btn", testid "rule-back-to-list-btn", onClick BackToList ] [ text "Back to List" ]
            ]
        , if model.error /= "" then
            div [ class "dm-error" ] [ text model.error ]

          else
            text ""
        , case model.toast of
            Just ( ok, msg ) ->
                div
                    (testid "rule-test-toast"
                        :: css
                            [ ( "padding", "10px 14px" )
                            , ( "border-radius", "8px" )
                            , ( "margin-bottom", "12px" )
                            , ( "font-size", "13px" )
                            , ( "background", ifElse ok "rgba(34,197,94,0.12)" "rgba(239,68,68,0.12)" )
                            , ( "border", "1px solid " ++ ifElse ok "rgba(34,197,94,0.35)" "rgba(239,68,68,0.35)" )
                            , ( "color", ifElse ok "#22c55e" "#ef4444" )
                            , ( "display", "flex" )
                            , ( "justify-content", "space-between" )
                            , ( "align-items", "center" )
                            , ( "gap", "12px" )
                            ]
                    )
                    [ span [] [ text msg ]
                    , button
                        (onClick DismissToast
                            :: css [ ( "background", "none" ), ( "border", "none" ), ( "color", "inherit" ), ( "cursor", "pointer" ), ( "font-size", "16px" ), ( "padding", "0 4px" ) ]
                        )
                        [ text "✕" ]
                    ]

            Nothing ->
                text ""
        , case model.form of
            Just f ->
                Html.map FormMsg (Form.view shared.devices (Maybe.withDefault "America/Sao_Paulo" shared.timezone) f)

            Nothing ->
                if List.isEmpty model.rules then
                    div [ class "dm-empty" ]
                        [ p [] [ text "No automation rules yet." ]
                        , p [] [ text "Click ", strong [] [ text "+ New Rule" ], text " to create your first automation." ]
                        , p [ style "margin-top" "8px", style "font-size" "13px" ] [ text "Example: Turn on pool pump when battery SOC > 90% and PV power > 1000W" ]
                        ]

                else
                    div (css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "12px" ) ])
                        (List.map
                            (\r ->
                                Card.view
                                    { devices = shared.devices
                                    , zone = shared.zone
                                    , onToggle = Toggle r
                                    , onEdit = OpenEdit r
                                    , onDelete = AskDelete r
                                    , onTest = AskTrigger r
                                    }
                                    r
                            )
                            model.rules
                        )
        ]


ifElse : Bool -> a -> a -> a
ifElse c a b =
    if c then
        a

    else
        b
