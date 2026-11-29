module Pages.GettingStarted exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Placeholder: not ported yet. See Shared for the page interface.
-}

import Html exposing (Html, div, text)
import Html.Attributes exposing (class)
import Shared exposing (Effect, Event, Shared)


type alias Model =
    {}


type Msg
    = NoOp


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( {}, Cmd.none )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update _ _ model =
    ( model, Cmd.none, [] )


view : Shared -> Model -> Html Msg
view _ _ =
    div [ class "gs", Shared.testid "getting-started" ] [ div [ class "loading" ] [ text "GettingStarted" ] ]


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.none


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing
