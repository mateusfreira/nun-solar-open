module Widgets.Toasts exposing (Model, Msg, init, onEvent, subscriptions, update, view, push)

{-| Placeholder: not ported yet. Lives on every page (see Main).
-}

import Html exposing (Html, text)
import Shared exposing (Effect, Event, Shared, ToastLevel)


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


{-| `page`: the current page path, or Nothing when it should not be cast. -}
view : Shared -> { page : Maybe String, pageLabel : String, collapsed : Bool } -> Model -> Html Msg
view _ _ _ =
    text ""


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.none


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


push : ToastLevel -> String -> Model -> ( Model, Cmd Msg )
push _ _ model =
    ( model, Cmd.none )
