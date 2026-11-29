module Pages.Events exposing (Event, Model, Msg, eventDecoder, init, pushLive, update, view)

{-| Recent events (newest first); live events arrive through NunDB.
-}

import Api
import Html exposing (Html, div, p, span, text)
import Html.Attributes exposing (attribute, class, style)
import Http
import Json.Decode as D
import Time
import TimeFmt


type alias Event =
    { id : Maybe Int
    , timestamp : Int
    , kind : String
    , message : String
    }


eventDecoder : D.Decoder Event
eventDecoder =
    D.map4 Event
        (D.maybe (D.field "id" D.int))
        (D.field "timestamp" D.int)
        (D.field "type" D.string)
        (D.field "message" D.string)


type alias Model =
    { events : List Event }


type Msg
    = Loaded (Result Http.Error (List Event))


init : ( Model, Cmd Msg )
init =
    ( { events = [] }, Api.getJson "/api/events?limit=30" (D.list eventDecoder) Loaded )


update : Msg -> Model -> Model
update msg model =
    case msg of
        Loaded (Ok evs) ->
            { model | events = evs }

        Loaded (Err _) ->
            model


pushLive : Event -> Model -> Model
pushLive e model =
    if List.any (\x -> x.id /= Nothing && x.id == e.id) model.events then
        model

    else
        { model | events = List.take 50 (e :: model.events) }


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

        _ ->
            "var(--text-secondary)"


testid : String -> Html.Attribute msg
testid =
    attribute "data-testid"


view : Time.Zone -> Model -> Html Msg
view zone model =
    div [ class "events-section", testid "events-section" ]
        [ div [ class "card-title" ] [ text "Recent Events" ]
        , div [ class "event-list", testid "event-list" ]
            (if List.isEmpty model.events then
                [ p [ style "color" "var(--text-secondary)", style "font-size" "14px", style "padding" "16px 0" ] [ text "No events yet" ] ]

             else
                List.map
                    (\e ->
                        div [ class "event-item", testid "event-item", attribute "data-event-type" e.kind ]
                            [ span [ class "event-time", testid "event-time" ] [ text (TimeFmt.hhmmss zone e.timestamp) ]
                            , span [ class "event-type", testid "event-type", style "color" (typeColor e.kind) ] [ text e.kind ]
                            , span [ class "event-message", testid "event-message" ] [ text e.message ]
                            ]
                    )
                    model.events
            )
        ]
