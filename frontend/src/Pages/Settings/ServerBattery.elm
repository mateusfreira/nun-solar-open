module Pages.Settings.ServerBattery exposing (Model, Msg, ago, init, subscriptions, update, view)

{-| Live battery of the homelab servers (Settings → Server Battery).
-}

import Api
import Html exposing (Html, button, div, span, strong, text)
import Html.Attributes as A exposing (class, style, type_)
import Html.Events exposing (onClick)
import Http
import Json.Decode as D
import Shared exposing (testid)
import Time
import Url


type alias Host =
    { host : String
    , state : String
    , percent : Maybe Float
    , onAC : Maybe Bool
    , charging : Bool
    , source : String
    , reportedAt : Maybe Int
    }


type alias Status =
    { enabled : Bool
    , threshold : Float
    , hosts : List Host
    }


type alias Model =
    { status : Maybe Status
    , error : String
    }


type Msg
    = Load
    | Loaded (Result Http.Error Status)
    | Forget String
    | Forgotten (Result Http.Error ())


decoder : D.Decoder Status
decoder =
    D.map3 Status
        (D.oneOf [ D.field "enabled" D.bool, D.succeed True ])
        (D.oneOf [ D.field "threshold" D.float, D.succeed 80 ])
        (D.oneOf
            [ D.field "hosts"
                (D.list
                    (D.map7 Host
                        (D.field "host" D.string)
                        (D.oneOf [ D.field "state" D.string, D.succeed "unknown" ])
                        (D.oneOf [ D.field "percent" (D.nullable D.float), D.succeed Nothing ])
                        (D.oneOf [ D.field "onAC" (D.nullable D.bool), D.succeed Nothing ])
                        (D.oneOf [ D.field "charging" D.bool, D.succeed False ])
                        (D.oneOf [ D.field "source" D.string, D.succeed "push" ])
                        (D.oneOf [ D.field "reportedAt" (D.nullable D.int), D.succeed Nothing ])
                    )
                )
            , D.succeed []
            ]
        )


load : Cmd Msg
load =
    Api.getJson "/api/server-power" decoder Loaded


init : ( Model, Cmd Msg )
init =
    ( { status = Nothing, error = "" }, load )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Load ->
            ( model, load )

        Loaded (Ok s) ->
            ( { model | status = Just s, error = "" }, Cmd.none )

        Loaded (Err e) ->
            ( { model | error = Api.errorMessage e }, Cmd.none )

        Forget host ->
            ( model, Api.request "DELETE" ("/api/server-power/hosts/" ++ Url.percentEncode host) Http.emptyBody (D.succeed ()) Forgotten )

        Forgotten _ ->
            ( model, load )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Time.every 30000 (\_ -> Load)


ago : Int -> String
ago ms =
    let
        s =
            max 0 (round (toFloat ms / 1000))

        m =
            round (toFloat s / 60)

        h =
            round (toFloat m / 60)
    in
    if s < 90 then
        String.fromInt s ++ "s ago"

    else if m < 90 then
        String.fromInt m ++ " min ago"

    else if h < 48 then
        String.fromInt h ++ " h ago"

    else
        String.fromInt (round (toFloat h / 24)) ++ " d ago"


stateStyle : String -> ( String, String )
stateStyle state =
    case state of
        "ok" ->
            ( "OK", "#22c55e" )

        "low" ->
            ( "LOW", "#f59e0b" )

        "offline" ->
            ( "OFFLINE", "#ef4444" )

        _ ->
            ( "—", "var(--text-secondary)" )


power : Host -> String
power h =
    if h.charging then
        "⚡ charging"

    else
        case h.onAC of
            Just True ->
                "🔌 on power"

            Just False ->
                "🔋 on battery"

            Nothing ->
                ""


num : Float -> String
num =
    String.fromFloat


view : Int -> Model -> Html Msg
view now model =
    div
        [ testid "server-battery-status"
        , style "background" "var(--bg-primary)"
        , style "border" "1px solid var(--border)"
        , style "border-radius" "8px"
        , style "padding" "10px 12px"
        , style "margin-bottom" "12px"
        , style "display" "grid"
        , style "gap" "8px"
        ]
        ((if model.error /= "" then
            [ div [ style "font-size" "12px", style "color" "#ef4444" ] [ text ("Could not load server status: " ++ model.error) ] ]

          else
            []
         )
            ++ (case model.status of
                    Nothing ->
                        []

                    Just status ->
                        (if List.isEmpty status.hosts then
                            [ div [ style "font-size" "12px", style "color" "var(--text-secondary)" ] [ text "No server has reported yet." ] ]

                         else
                            []
                        )
                            ++ List.map (hostRow now status) status.hosts
                            ++ (if not status.enabled then
                                    [ div [ style "font-size" "12px", style "color" "#f59e0b" ] [ text "Alerts are off — battery is still tracked." ] ]

                                else
                                    []
                               )
               )
        )


hostRow : Int -> Status -> Host -> Html Msg
hostRow now status h =
    let
        ( label, color ) =
            stateStyle h.state

        pct =
            Maybe.withDefault 0 h.percent

        barColor =
            if h.state == "offline" then
                "var(--text-secondary)"

            else if pct < status.threshold then
                "#f59e0b"

            else
                "#22c55e"

        tid =
            "server-battery-" ++ h.host
    in
    div
        [ testid tid
        , A.attribute "data-state" h.state
        , A.attribute "data-percent" (h.percent |> Maybe.map num |> Maybe.withDefault "")
        , style "display" "grid"
        , style "grid-template-columns" "minmax(90px, auto) 1fr auto"
        , style "gap" "4px 10px"
        , style "align-items" "center"
        ]
        [ strong [ style "font-size" "13px", style "color" "var(--text-primary)" ] [ text h.host ]
        , div [ style "position" "relative", style "height" "18px", style "background" "var(--bg-secondary)", style "border" "1px solid var(--border)", style "border-radius" "4px", style "overflow" "hidden" ]
            [ div [ style "width" (num pct ++ "%"), style "height" "100%", style "background" barColor, style "opacity" "0.85" ] []
            , div
                [ style "position" "absolute"
                , style "top" "0"
                , style "bottom" "0"
                , style "left" (num status.threshold ++ "%")
                , style "border-left" "2px dashed var(--text-secondary)"
                , A.title ("Alert below " ++ num status.threshold ++ "%")
                ]
                []
            , span [ testid (tid ++ "-pct"), style "position" "absolute", style "inset" "0", style "display" "grid", style "place-items" "center", style "font-size" "11px", style "font-weight" "700", style "color" "var(--text-primary)" ]
                [ text (h.percent |> Maybe.map (\p -> num p ++ "%") |> Maybe.withDefault "—") ]
            ]
        , span
            [ testid (tid ++ "-state")
            , style "font-size" "10px"
            , style "font-weight" "800"
            , style "color" color
            , style "border" ("1px solid " ++ color)
            , style "border-radius" "999px"
            , style "padding" "1px 8px"
            , style "text-align" "center"
            ]
            [ text label ]
        , span [] []
        , span [ style "font-size" "11px", style "color" "var(--text-secondary)", style "display" "flex", style "flex-wrap" "wrap", style "gap" "2px 10px" ]
            (span [ testid (tid ++ "-power") ] [ text (power h) ]
                :: (case h.reportedAt of
                        Just at ->
                            [ span []
                                [ text
                                    ((if h.source == "local" then
                                        "read locally"

                                      else
                                        "reported"
                                     )
                                        ++ " "
                                        ++ ago (now - at)
                                    )
                                ]
                            ]

                        Nothing ->
                            []
                   )
            )
        , if h.source == "push" then
            button
                [ type_ "button"
                , class "dm-btn dm-btn-sm"
                , testid (tid ++ "-forget")
                , A.title "Stop tracking this server (e.g. retired). It reappears on its next report."
                , onClick (Forget h.host)
                , style "font-size" "11px"
                , style "padding" "2px 8px"
                ]
                [ text "Forget" ]

          else
            span [] []
        ]
