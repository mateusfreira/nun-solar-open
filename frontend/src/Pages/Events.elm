module Pages.Events exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Recent events (newest first); live events arrive through NunDB.
-}

import Api
import Html exposing (Html, div, p, span, text)
import Html.Attributes exposing (attribute, class, style)
import Http
import Json.Decode as D
import Shared exposing (Effect, Event, Shared, testid)
import TimeFmt


type alias Model =
    { events : List Event }


type Msg
    = Loaded (Result Http.Error (List Event))
    | Live Event


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { events = [] }, Api.getJson "/api/events?limit=30" (D.list Shared.eventDecoder) Loaded )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update _ msg model =
    case msg of
        Loaded (Ok evs) ->
            ( { model | events = evs }, Cmd.none, [] )

        Loaded (Err _) ->
            ( model, Cmd.none, [] )

        Live e ->
            if List.any (\x -> x.id /= Nothing && x.id == e.id) model.events then
                ( model, Cmd.none, [] )

            else
                ( { model | events = List.take 50 (e :: model.events) }, Cmd.none, [] )


onEvent : Event -> Maybe Msg
onEvent e =
    Just (Live e)


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.none


typeColor : String -> String
typeColor t =
    case t of
        "action_executed" ->
            "var(--accent-battery)"

        "action_failed" ->
            "var(--accent-load)"

        "action_fallback_executed" ->
            "var(--accent-solar)"

        "rule_triggered" ->
            "var(--accent-solar)"

        "device_error" ->
            "var(--accent-load)"

        "system_start" ->
            "var(--accent-grid)"

        -- A task that is due or a warranty about to end.
        "maintenance" ->
            "var(--accent-solar)"

        _ ->
            "var(--text-secondary)"


view : Shared -> Model -> Html Msg
view shared model =
    div [ class "events-section", testid "events-section" ]
        [ div [ class "card-title" ] [ text "Recent Events" ]
        , div [ class "event-list", testid "event-list" ]
            (if List.isEmpty model.events then
                [ p [ style "color" "var(--text-secondary)", style "font-size" "14px", style "padding" "16px 0" ] [ text "No events yet" ] ]

             else
                List.map
                    (\e ->
                        div [ class "event-item", testid "event-item", attribute "data-event-type" e.kind ]
                            [ span [ class "event-time", testid "event-time" ] [ text (TimeFmt.hhmmss shared.zone e.timestamp) ]
                            , span [ class "event-type", testid "event-type", style "color" (typeColor e.kind) ] [ text e.kind ]
                            , span [ class "event-message", testid "event-message" ] [ text e.message ]
                            ]
                    )
                    model.events
            )
        ]
