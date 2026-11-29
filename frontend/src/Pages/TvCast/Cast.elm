module Pages.TvCast.Cast exposing
    ( Ask
    , Device
    , Model
    , Msg
    , Notice
    , Overview
    , ShowError(..)
    , apply
    , castIcon
    , errorText
    , fail
    , finish
    , init
    , overviewDecoder
    , refresh
    , start
    , statePill
    , subscriptions
    , tvIcon
    , update
    , show
    , stop
    , cancelAsk
    )

{-| The TVs and what can be done with them: one place for the TV page
(Sidebar → TV) and the Cast control in the app shell, so both ask before
replacing Netflix and both say the same things (React useCast + cast-parts).
-}

import Html exposing (Html, i, span, text)
import Html.Attributes exposing (attribute, class)
import Http
import Json.Decode as D
import Json.Encode as E
import Process
import Shared exposing (Shared, testid)
import Svg
import Svg.Attributes as SA
import Task
import Time


type alias Device =
    { id : String
    , name : String
    , host : String
    , model : String
    , state : String
    , app : Maybe String
    }


type alias Overview =
    { pageUrl : Maybe String
    , baseUrl : String
    , baseUrlSource : String
    , devices : List Device
    , subnets : List String
    }


type alias Notice =
    { tone : String, text : String }


{-| The TV is in use: ask before taking it over. `path` = what was about to be sent.
-}
type alias Ask =
    { id : String, app : String, path : Maybe String }


type alias Model =
    { data : Maybe Overview
    , loadError : Maybe String
    , working : Maybe String
    , notice : Maybe Notice
    , ask : Maybe Ask
    }


type ShowError
    = Busy String
    | Failed String


type Msg
    = Refresh
    | Loaded (Result Http.Error Overview)
    | Shown Device (Maybe String) (Result ShowError ())
    | Stopped Device (Result Http.Error ())


deviceDecoder : D.Decoder Device
deviceDecoder =
    D.map6 Device
        (D.field "id" D.string)
        (D.oneOf [ D.field "name" D.string, D.succeed "" ])
        (D.oneOf [ D.field "host" D.string, D.succeed "" ])
        (D.oneOf [ D.field "model" D.string, D.succeed "" ])
        (D.oneOf [ D.field "state" D.string, D.succeed "idle" ])
        (D.maybe (D.field "app" D.string))


overviewDecoder : D.Decoder Overview
overviewDecoder =
    D.map5 Overview
        (D.oneOf [ D.field "pageUrl" (D.nullable D.string), D.succeed Nothing ])
        (D.oneOf [ D.field "baseUrl" D.string, D.succeed "" ])
        (D.oneOf [ D.field "baseUrlSource" D.string, D.succeed "none" ])
        (D.oneOf [ D.field "devices" (D.list deviceDecoder), D.succeed [] ])
        (D.oneOf [ D.field "subnets" (D.list D.string), D.succeed [] ])


init : Model
init =
    { data = Nothing, loadError = Nothing, working = Nothing, notice = Nothing, ask = Nothing }


refresh : Cmd Msg
refresh =
    Http.request
        { method = "GET"
        , headers = []
        , url = "/api/cast"
        , body = Http.emptyBody
        , expect = expectApi overviewDecoder Loaded
        , timeout = Just 30000
        , tracker = Nothing
        }


{-| Errors carry the server's `{error}` text.
-}
expectApi : D.Decoder a -> (Result Http.Error a -> msg) -> Http.Expect msg
expectApi decoder toMsg =
    Http.expectStringResponse toMsg
        (\resp ->
            case resp of
                Http.GoodStatus_ _ body ->
                    D.decodeString decoder
                        (if String.isEmpty (String.trim body) then
                            "null"

                         else
                            body
                        )
                        |> Result.mapError (D.errorToString >> Http.BadBody)

                Http.BadStatus_ meta body ->
                    case D.decodeString (D.field "error" D.string) body of
                        Ok m ->
                            Err (Http.BadBody m)

                        Err _ ->
                            Err (Http.BadStatus meta.statusCode)

                Http.Timeout_ ->
                    Err Http.Timeout

                Http.NetworkError_ ->
                    Err Http.NetworkError

                Http.BadUrl_ u ->
                    Err (Http.BadUrl u)
        )


errorText : Http.Error -> String
errorText e =
    case e of
        Http.BadBody m ->
            m

        Http.BadStatus s ->
            "HTTP " ++ String.fromInt s

        Http.Timeout ->
            "Request timed out"

        Http.NetworkError ->
            "Failed to fetch"

        Http.BadUrl u ->
            "Bad URL " ++ u


{-| Take a fresh list from a reply that carries one.
-}
apply : Overview -> Model -> Model
apply o model =
    { model | data = Just o, loadError = Nothing }


{-| One action at a time: marks it as running and clears the last notice.
-}
start : String -> Model -> Model
start key model =
    { model | working = Just key, notice = Nothing }


finish : Maybe Notice -> Model -> Model
finish notice model =
    { model | working = Nothing, notice = notice }


fail : Http.Error -> Model -> Model
fail err =
    finish (Just { tone = "error", text = errorText err })


{-| Sends a page to the TV: `path` is a dashboard route, Nothing = the TV dashboard.
-}
show : Device -> { replace : Bool, path : Maybe String } -> Model -> ( Model, Cmd Msg )
show d opts model =
    let
        m =
            start ("show:" ++ d.id) model
    in
    ( { m | ask = Nothing }
    , Http.request
        { method = "POST"
        , headers = []
        , url = "/api/cast/devices/" ++ d.id ++ "/show"
        , body =
            Http.jsonBody
                (E.object
                    (( "replace", E.bool opts.replace )
                        :: (case opts.path of
                                Just p ->
                                    [ ( "path", E.string p ) ]

                                Nothing ->
                                    []
                           )
                    )
                )
        , expect = expectShow (Shown d opts.path)
        , timeout = Just 60000
        , tracker = Nothing
        }
    )


expectShow : (Result ShowError () -> msg) -> Http.Expect msg
expectShow toMsg =
    Http.expectStringResponse toMsg
        (\resp ->
            case resp of
                Http.GoodStatus_ _ _ ->
                    Ok ()

                Http.BadStatus_ meta body ->
                    let
                        busy =
                            D.decodeString (D.field "busy" (D.oneOf [ D.string, D.map String.fromInt D.int ])) body |> Result.toMaybe

                        msg =
                            D.decodeString (D.field "error" D.string) body |> Result.withDefault ("HTTP " ++ String.fromInt meta.statusCode)
                    in
                    case ( meta.statusCode, busy ) of
                        ( 409, Just app ) ->
                            Err (Busy app)

                        _ ->
                            Err (Failed msg)

                Http.Timeout_ ->
                    Err (Failed "Request timed out")

                Http.NetworkError_ ->
                    Err (Failed "Failed to fetch")

                Http.BadUrl_ u ->
                    Err (Failed ("Bad URL " ++ u))
        )


stop : Device -> Model -> ( Model, Cmd Msg )
stop d model =
    ( start ("stop:" ++ d.id) model
    , Http.request
        { method = "POST"
        , headers = []
        , url = "/api/cast/devices/" ++ d.id ++ "/stop"
        , body = Http.jsonBody (E.object [ ( "force", E.bool False ) ])
        , expect = expectApi (D.succeed ()) (Stopped d)
        , timeout = Just 60000
        , tracker = Nothing
        }
    )


cancelAsk : Model -> Model
cancelAsk model =
    { model | ask = Nothing }


update : Shared -> Msg -> Model -> ( Model, Cmd Msg )
update s msg model =
    case msg of
        Refresh ->
            ( model, refresh )

        Loaded (Ok o) ->
            ( apply o model, Cmd.none )

        Loaded (Err e) ->
            ( { model | loadError = Just (errorText e) }, Cmd.none )

        Shown d _ (Ok ()) ->
            -- The TV needs a moment to load the page before it reports the new state.
            ( finish (Just { tone = "ok", text = Shared.tv s "tvcast.sent" [ ( "name", d.name ) ] }) model
            , Cmd.batch [ refresh, Process.sleep 4000 |> Task.perform (\_ -> Refresh) ]
            )

        Shown d path (Err (Busy app)) ->
            ( { model | working = Nothing, ask = Just { id = d.id, app = app, path = path } }, Cmd.none )

        Shown _ _ (Err (Failed m)) ->
            ( finish (Just { tone = "error", text = m }) model, Cmd.none )

        Stopped d (Ok ()) ->
            ( finish (Just { tone = "ok", text = Shared.tv s "tvcast.stopped" [ ( "name", d.name ) ] }) model, refresh )

        Stopped _ (Err e) ->
            ( fail e model, Cmd.none )


{-| Each refresh asks every TV what it is doing, so somebody starting Netflix shows up.
-}
subscriptions : Bool -> Sub Msg
subscriptions active =
    if active then
        Time.every 12000 (\_ -> Refresh)

    else
        Sub.none



-- PARTS


{-| What a TV is doing right now, as a coloured pill.
-}
statePill : Shared -> Device -> String -> Html msg
statePill s d tid =
    let
        label =
            if d.state == "busy" then
                Shared.tv s "tvcast.state.busy" [ ( "app", Maybe.withDefault "?" d.app ) ]

            else
                Shared.t s ("tvcast.state." ++ d.state)
    in
    span [ class ("tvc-state is-" ++ d.state), testid tid, attribute "data-state" d.state ] [ i [] [], text label ]


tvIcon : String -> Html msg
tvIcon cls =
    Svg.svg [ SA.class cls, SA.viewBox "0 0 24 24", SA.fill "none", SA.stroke "currentColor", SA.strokeWidth "1.6", SA.strokeLinecap "round", SA.strokeLinejoin "round", attribute "aria-hidden" "true" ]
        [ Svg.path [ SA.d "M4 5h16a1 1 0 011 1v10a1 1 0 01-1 1H4a1 1 0 01-1-1V6a1 1 0 011-1z M8 21h8 M12 17v4" ] [] ]


{-| The "cast" glyph: a screen with waves coming from its corner.
-}
castIcon : Html msg
castIcon =
    Svg.svg [ SA.width "20", SA.height "20", SA.viewBox "0 0 24 24", SA.fill "none", SA.stroke "currentColor", SA.strokeWidth "1.6", SA.strokeLinecap "round", SA.strokeLinejoin "round", attribute "aria-hidden" "true" ]
        [ Svg.path [ SA.d "M3 8V6a1 1 0 011-1h16a1 1 0 011 1v12a1 1 0 01-1 1h-6 M3 12a7 7 0 017 7 M3 15.5A3.5 3.5 0 016.5 19 M3 19h.01" ] [] ]
