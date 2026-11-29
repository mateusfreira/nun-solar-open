module Pages.Settings exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Settings: every server setting in groups, plus the Telegram extras, the
server battery, the house photo, Google Nest connection and address lookup.
-}

import Api
import Dict exposing (Dict)
import Html exposing (Html, button, div, h2, h3, input, label, option, p, select, span, text)
import Html.Attributes as A exposing (class, placeholder, style, type_, value)
import Html.Events exposing (on, onClick, onInput)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Settings.Defs as Defs exposing (Group, SettingDef)
import Pages.Settings.ServerBattery as Battery
import Pages.Settings.Telegram as Telegram
import Pages.TvCast.Photo as TvPhoto
import Ports
import Set exposing (Set)
import Shared exposing (Effect(..), Event, Shared, testid)
import Url


type alias NestStatus =
    { connected : Bool, deviceCount : Maybe Int }


type alias GeoResult =
    { name : String, lat : String, lon : String }


type alias Model =
    { values : Dict String String
    , original : Dict String String
    , loading : Bool
    , saving : Bool
    , message : Maybe ( Bool, String )
    , revealed : Set String
    , telegramTesting : Bool
    , nest : Maybe NestStatus
    , nestPaste : String
    , nestBusy : Bool
    , address : String
    , geocoding : Bool
    , geoResults : List GeoResult
    , geoError : String
    , telegram : Telegram.Model
    , battery : Battery.Model
    , photo : TvPhoto.Model
    }


type Msg
    = Loaded (Result Http.Error (Dict String String))
    | Change String String
    | ToggleReveal String
    | Save
    | Saved (Result Http.Error (Dict String String))
    | TelegramTest
    | TelegramSavedThenTest (Result Http.Error (Dict String String))
    | TelegramTested (Result Http.Error ())
    | NestLoaded (Result Http.Error NestStatus)
    | NestConnect
    | NestSavedThenUrl (Result Http.Error (Dict String String))
    | NestUrl (Result Http.Error String)
    | NestPaste String
    | NestExchange
    | NestExchanged (Result Http.Error ())
    | SetAddress String
    | Lookup
    | GeoLoaded (Result Http.Error (List GeoResult))
    | ApplyGeo GeoResult
    | TelegramMsg Telegram.Msg
    | BatteryMsg Battery.Msg
    | PhotoMsg TvPhoto.Msg


settingsDecoder : D.Decoder (Dict String String)
settingsDecoder =
    D.dict
        (D.oneOf
            [ D.string
            , D.float |> D.map String.fromFloat
            , D.bool
                |> D.map
                    (\b ->
                        if b then
                            "true"

                        else
                            "false"
                    )
            , D.succeed ""
            ]
        )


nestDecoder : D.Decoder NestStatus
nestDecoder =
    D.map2 NestStatus
        (D.oneOf [ D.field "connected" D.bool, D.succeed False ])
        (D.maybe (D.field "deviceCount" D.int))


init : Shared -> ( Model, Cmd Msg )
init _ =
    let
        ( tg, tgCmd ) =
            Telegram.init

        ( bat, batCmd ) =
            Battery.init

        ( photo, photoCmd ) =
            TvPhoto.init "settings"
    in
    ( { values = Dict.empty
      , original = Dict.empty
      , loading = True
      , saving = False
      , message = Nothing
      , revealed = Set.empty
      , telegramTesting = False
      , nest = Nothing
      , nestPaste = ""
      , nestBusy = False
      , address = ""
      , geocoding = False
      , geoResults = []
      , geoError = ""
      , telegram = tg
      , battery = bat
      , photo = photo
      }
    , Cmd.batch
        [ Api.getJson "/api/settings" settingsDecoder Loaded
        , refreshNest
        , Cmd.map TelegramMsg tgCmd
        , Cmd.map BatteryMsg batCmd
        , Cmd.map PhotoMsg photoCmd
        ]
    )


refreshNest : Cmd Msg
refreshNest =
    Api.getJson "/api/nest/status" nestDecoder NestLoaded


putSettings : Dict String String -> (Result Http.Error (Dict String String) -> msg) -> Cmd msg
putSettings values =
    Api.sendJson "PUT" "/api/settings" (E.dict identity E.string values) settingsDecoder


{-| Tells the rest of the app the saved settings (the Freira bubble follows
`freira_enabled` without a reload): `{kind: "settings.saved", settings}`.
-}
announce : Dict String String -> Cmd msg
announce values =
    Ports.js (E.object [ ( "kind", E.string "settings.saved" ), ( "settings", E.dict identity E.string values ) ])


adopt : Dict String String -> Model -> Model
adopt updated model =
    { model | values = updated, original = updated }


get : String -> Dict String String -> String
get key values =
    Dict.get key values |> Maybe.withDefault ""


hasChanges : Model -> Bool
hasChanges model =
    model.values /= model.original


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        Loaded (Ok data) ->
            ( { model | values = data, original = data, loading = False }, Cmd.none, [] )

        Loaded (Err e) ->
            ( { model | loading = False, message = Just ( False, "Failed to load settings: " ++ Api.errorMessage e ) }, Cmd.none, [] )

        Change key v ->
            ( { model | values = Dict.insert key v model.values }, Cmd.none, [] )

        ToggleReveal key ->
            ( { model
                | revealed =
                    if Set.member key model.revealed then
                        Set.remove key model.revealed

                    else
                        Set.insert key model.revealed
              }
            , Cmd.none
            , []
            )

        Save ->
            ( { model | saving = True, message = Nothing }, putSettings model.values Saved, [] )

        Saved (Ok updated) ->
            ( adopt updated { model | saving = False, message = Just ( True, "Settings saved. Some changes may require a server restart to take full effect." ) }
            , announce updated
            , []
            )

        Saved (Err e) ->
            ( { model | saving = False, message = Just ( False, "Failed to save: " ++ Api.errorMessage e ) }, Cmd.none, [] )

        TelegramTest ->
            let
                changed key =
                    get key model.values /= get key model.original
            in
            if changed "telegram_bot_token" || changed "telegram_chat_id" then
                ( { model | telegramTesting = True, message = Nothing }, putSettings model.values TelegramSavedThenTest, [] )

            else
                ( { model | telegramTesting = True, message = Nothing }, telegramTest, [] )

        TelegramSavedThenTest (Ok updated) ->
            ( adopt updated model, Cmd.batch [ announce updated, telegramTest ], [] )

        TelegramSavedThenTest (Err e) ->
            ( { model | telegramTesting = False, message = Just ( False, "Telegram test failed: " ++ Api.errorMessage e ) }, Cmd.none, [] )

        TelegramTested (Ok ()) ->
            ( { model | telegramTesting = False, message = Just ( True, "Test message sent! Check your Telegram." ) }, Cmd.none, [] )

        TelegramTested (Err e) ->
            ( { model | telegramTesting = False, message = Just ( False, "Telegram test failed: " ++ Api.errorMessage e ) }, Cmd.none, [] )

        NestLoaded r ->
            ( { model | nest = Result.toMaybe r }, Cmd.none, [] )

        NestConnect ->
            if hasChanges model then
                ( { model | nestBusy = True, message = Nothing }, putSettings model.values NestSavedThenUrl, [] )

            else
                ( { model | nestBusy = True, message = Nothing }, nestUrl, [] )

        NestSavedThenUrl (Ok updated) ->
            ( adopt updated model, Cmd.batch [ announce updated, nestUrl ], [] )

        NestSavedThenUrl (Err e) ->
            ( { model | nestBusy = False, message = Just ( False, "Nest connect failed: " ++ Api.errorMessage e ) }, Cmd.none, [] )

        NestUrl (Ok url) ->
            -- The original opens Google's consent page in a new tab; there is no
            -- window.open port, so this page navigates to it.
            ( { model | nestBusy = False }, Cmd.none, [ LoadUrl url ] )

        NestUrl (Err e) ->
            ( { model | nestBusy = False, message = Just ( False, "Nest connect failed: " ++ Api.errorMessage e ) }, Cmd.none, [] )

        NestPaste s ->
            ( { model | nestPaste = s }, Cmd.none, [] )

        NestExchange ->
            ( { model | nestBusy = True, message = Nothing }
            , Api.sendJson "POST" "/api/nest/oauth/exchange" (E.object [ ( "url", E.string (String.trim model.nestPaste) ) ]) (D.succeed ()) NestExchanged
            , []
            )

        NestExchanged (Ok ()) ->
            ( { model | nestBusy = False, nestPaste = "", message = Just ( True, "Google Nest connected!" ) }, refreshNest, [] )

        NestExchanged (Err e) ->
            ( { model | nestBusy = False, message = Just ( False, "Nest connect failed: " ++ Api.errorMessage e ) }, Cmd.none, [] )

        SetAddress s ->
            ( { model | address = s }, Cmd.none, [] )

        Lookup ->
            if String.trim model.address == "" then
                ( model, Cmd.none, [] )

            else
                ( { model | geocoding = True, geoError = "", geoResults = [] }
                , Http.request
                    { method = "GET"
                    , headers = [ Http.header "Accept-Language" "en" ]
                    , url = "https://nominatim.openstreetmap.org/search?q=" ++ Url.percentEncode (String.trim model.address) ++ "&format=json&limit=5"
                    , body = Http.emptyBody
                    , expect =
                        Http.expectJson GeoLoaded
                            (D.list
                                (D.map3 GeoResult
                                    (D.field "display_name" D.string)
                                    (D.field "lat" D.string)
                                    (D.field "lon" D.string)
                                )
                            )
                    , timeout = Just 20000
                    , tracker = Nothing
                    }
                , []
                )

        GeoLoaded (Ok []) ->
            ( { model | geocoding = False, geoError = "No results found. Try a more specific address." }, Cmd.none, [] )

        GeoLoaded (Ok results) ->
            ( { model | geocoding = False, geoResults = results }, Cmd.none, [] )

        GeoLoaded (Err _) ->
            ( { model | geocoding = False, geoError = "Geocoding failed. Check your internet connection." }, Cmd.none, [] )

        ApplyGeo r ->
            ( { model | values = model.values |> Dict.insert "solar_lat" r.lat |> Dict.insert "solar_lon" r.lon, geoResults = [], address = "" }, Cmd.none, [] )

        TelegramMsg tm ->
            let
                ( tg, cmd, changes ) =
                    Telegram.update shared model.values tm model.telegram
            in
            ( { model | telegram = tg, values = List.foldl (\( k, v ) acc -> Dict.insert k v acc) model.values changes }, Cmd.map TelegramMsg cmd, [] )

        BatteryMsg bm ->
            let
                ( bat, cmd ) =
                    Battery.update bm model.battery
            in
            ( { model | battery = bat }, Cmd.map BatteryMsg cmd, [] )

        PhotoMsg pm ->
            let
                ( photo, cmd, _ ) =
                    TvPhoto.update shared pm model.photo
            in
            ( { model | photo = photo }, Cmd.map PhotoMsg cmd, [] )


telegramTest : Cmd Msg
telegramTest =
    Api.request "POST" "/api/telegram/test" Http.emptyBody (D.succeed ()) TelegramTested


nestUrl : Cmd Msg
nestUrl =
    Api.getJson "/api/nest/oauth/url" (D.field "url" D.string) NestUrl


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    Sub.batch
        [ Sub.map BatteryMsg (Battery.subscriptions model.battery)
        , Sub.map PhotoMsg (TvPhoto.subscriptions model.photo)
        ]



-- VIEW


view : Shared -> Model -> Html Msg
view shared model =
    if model.loading then
        div [ class "loading" ] [ text "Loading settings..." ]

    else
        div [ class "set-page", style "max-width" "720px", style "margin" "0 auto" ]
            ([ div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "center", style "margin-bottom" "16px" ]
                [ h2 [ style "margin" "0", style "font-size" "20px", style "color" "var(--text-primary)" ] [ text "Settings" ]
                , saveButton [ testid "settings-save-top" ] model (model.saving || not (hasChanges model))
                ]
             , case model.message of
                Just ( ok, msg ) ->
                    div
                        [ testid "settings-message"
                        , style "padding" "8px 14px"
                        , style "border-radius" "var(--radius)"
                        , style "margin-bottom" "16px"
                        , style "font-size" "13px"
                        , style "background" (ifElse ok "rgba(34,197,94,0.1)" "rgba(239,68,68,0.1)")
                        , style "border" ("1px solid " ++ ifElse ok "rgba(34,197,94,0.3)" "rgba(239,68,68,0.3)")
                        , style "color" (ifElse ok "#22c55e" "#ef4444")
                        ]
                        [ text msg ]

                Nothing ->
                    text ""
             ]
                ++ List.map (groupView shared model) Defs.groups
                ++ [ if hasChanges model then
                        div [ style "display" "flex", style "justify-content" "flex-end", style "margin-top" "8px", style "margin-bottom" "24px" ]
                            [ saveButton [] model model.saving ]

                     else
                        text ""
                   ]
            )


saveButton : List (Html.Attribute Msg) -> Model -> Bool -> Html Msg
saveButton attrs model isDisabled =
    button (attrs ++ [ class "dm-btn dm-btn-primary", onClick Save, A.disabled isDisabled, style "min-width" "100px" ])
        [ text (ifElse model.saving "Saving..." "Save All") ]


ifElse : Bool -> a -> a -> a
ifElse c a b =
    if c then
        a

    else
        b


groupView : Shared -> Model -> Group -> Html Msg
groupView shared model group =
    div
        [ testid ("settings-group-" ++ Defs.groupSlug group.title)
        , style "background" "var(--bg-secondary)"
        , style "border" "1px solid var(--border)"
        , style "border-radius" "var(--radius)"
        , style "padding" "16px"
        , style "margin-bottom" "12px"
        ]
        ([ h3 [ style "margin" "0 0 4px", style "font-size" "15px", style "color" "var(--text-primary)" ] [ text group.title ]
         , case group.description of
            Just d ->
                p [ style "margin" "0 0 12px", style "font-size" "12px", style "color" "var(--text-secondary)" ] [ text d ]

            Nothing ->
                text ""
         ]
            ++ (case group.title of
                    "Server Battery" ->
                        [ Html.map BatteryMsg (Battery.view shared.now model.battery) ]

                    "TV Dashboard" ->
                        [ Html.map PhotoMsg (TvPhoto.view shared { thumbnail = True } model.photo) ]

                    "Solar Installation" ->
                        [ geocodeBox model ]

                    _ ->
                        []
               )
            ++ [ div [ style "display" "grid", style "grid-template-columns" "repeat(auto-fill, minmax(280px, 1fr))", style "gap" "10px" ]
                    (List.map (settingField model) group.settings)
               ]
            ++ (case group.title of
                    "Google Nest" ->
                        [ nestBox model ]

                    "Telegram Notifications" ->
                        [ Html.map TelegramMsg (Telegram.view shared model.values model.telegram)
                        , div [ style "margin-top" "10px" ]
                            [ button
                                [ testid "telegram-test-btn"
                                , class "dm-btn dm-btn-sm"
                                , A.disabled (model.telegramTesting || get "telegram_bot_token" model.values == "" || get "telegram_chat_id" model.values == "")
                                , onClick TelegramTest
                                , style "padding" "6px 16px"
                                ]
                                [ text (ifElse model.telegramTesting "Sending..." "Send Test Message") ]
                            ]
                        ]

                    _ ->
                        []
               )
        )


settingField : Model -> SettingDef -> Html Msg
settingField model def =
    let
        isSecret =
            def.kind == "password"

        revealed =
            Set.member def.key model.revealed

        current =
            get def.key model.values

        changed =
            current /= get def.key model.original

        inputStyle =
            [ style "flex" "1", style "font-size" "13px" ]
    in
    label [ style "display" "block" ]
        ([ span
            [ style "font-size" "12px"
            , style "color" (ifElse changed "#f59e0b" "var(--text-secondary)")
            , style "font-weight" "600"
            , style "display" "block"
            , style "margin-bottom" "3px"
            ]
            ([ text def.label ]
                ++ (case def.unit of
                        Just u ->
                            [ span [ style "font-weight" "400", style "margin-left" "4px" ] [ text ("(" ++ u ++ ")") ] ]

                        Nothing ->
                            []
                   )
                ++ (if changed then
                        [ span [ style "margin-left" "6px", style "font-size" "10px" ] [ text "*" ] ]

                    else
                        []
                   )
            )
         , div [ style "display" "flex", style "gap" "4px" ]
            ((if def.kind == "select" then
                let
                    shown =
                        if current == "" then
                            List.head def.options |> Maybe.map Tuple.first |> Maybe.withDefault ""

                        else
                            current
                in
                select ([ testid ("settings-input-" ++ def.key), class "dm-input", value shown, onInput (Change def.key) ] ++ inputStyle)
                    (List.map (\( v, l ) -> option [ value v, A.selected (v == shown) ] [ text l ]) def.options)

              else
                input
                    ([ testid ("settings-input-" ++ def.key)
                     , class "dm-input"
                     , type_
                        (if isSecret && not revealed then
                            "password"

                         else if def.kind == "number" then
                            "number"

                         else
                            "text"
                        )
                     , value current
                     , placeholder def.placeholder
                     , onInput (Change def.key)
                     ]
                        ++ (if def.kind == "number" then
                                [ A.step "any" ]

                            else
                                []
                           )
                        ++ inputStyle
                    )
                    []
             )
                :: (if isSecret then
                        [ button
                            [ testid ("settings-reveal-" ++ def.key)
                            , type_ "button"
                            , class "dm-btn dm-btn-sm"
                            , onClick (ToggleReveal def.key)
                            , style "font-size" "11px"
                            , style "padding" "4px 8px"
                            , style "white-space" "nowrap"
                            ]
                            [ text (ifElse revealed "Hide" "Show") ]
                        ]

                    else
                        []
                   )
            )
         ]
            ++ (case def.hint of
                    Just h ->
                        [ span [ style "font-size" "10px", style "color" "var(--text-secondary)", style "margin-top" "2px", style "display" "block" ] [ text h ] ]

                    Nothing ->
                        []
               )
        )


geocodeBox : Model -> Html Msg
geocodeBox model =
    div
        [ testid "settings-geocode-box"
        , style "background" "var(--bg-primary)"
        , style "border" "1px solid var(--border)"
        , style "border-radius" "8px"
        , style "padding" "10px 12px"
        , style "margin-bottom" "12px"
        ]
        ([ span [ style "font-size" "12px", style "color" "var(--text-secondary)", style "font-weight" "600", style "display" "block", style "margin-bottom" "4px" ]
            [ text "Find coordinates from address" ]
         , div [ style "display" "flex", style "gap" "6px" ]
            [ input
                [ testid "settings-address-input"
                , class "dm-input"
                , type_ "text"
                , value model.address
                , placeholder "e.g. Rua das Flores 123, Rio de Janeiro"
                , onInput SetAddress
                , on "keydown"
                    (D.field "key" D.string
                        |> D.andThen
                            (\k ->
                                if k == "Enter" then
                                    D.succeed Lookup

                                else
                                    D.fail "ignore"
                            )
                    )
                , style "flex" "1"
                , style "font-size" "13px"
                ]
                []
            , button
                [ testid "settings-address-lookup"
                , class "dm-btn dm-btn-sm dm-btn-primary"
                , onClick Lookup
                , A.disabled (model.geocoding || String.trim model.address == "")
                , style "white-space" "nowrap"
                , style "padding" "6px 14px"
                ]
                [ text (ifElse model.geocoding "Searching..." "Lookup") ]
            ]
         ]
            ++ (if model.geoError /= "" then
                    [ div [ style "font-size" "11px", style "color" "#ef4444", style "margin-top" "4px" ] [ text model.geoError ] ]

                else
                    []
               )
            ++ (if List.isEmpty model.geoResults then
                    []

                else
                    [ div [ style "margin-top" "6px", style "display" "flex", style "flex-direction" "column", style "gap" "4px" ]
                        (List.map geoButton model.geoResults
                            ++ [ div [ style "font-size" "10px", style "color" "var(--text-secondary)", style "margin-top" "2px" ]
                                    [ text "Click a result to fill latitude and longitude. Powered by OpenStreetMap Nominatim." ]
                               ]
                        )
                    ]
               )
        )


fixed4 : String -> String
fixed4 s =
    case String.toFloat s of
        Just f ->
            let
                scaled =
                    round (abs f * 10000)

                intPart =
                    scaled // 10000

                frac =
                    String.padLeft 4 '0' (String.fromInt (modBy 10000 scaled))
            in
            (if f < 0 && scaled /= 0 then
                "-"

             else
                ""
            )
                ++ String.fromInt intPart
                ++ "."
                ++ frac

        Nothing ->
            "NaN"


geoButton : GeoResult -> Html Msg
geoButton r =
    button
        [ onClick (ApplyGeo r)
        , style "background" "var(--bg-secondary)"
        , style "border" "1px solid var(--border)"
        , style "border-radius" "6px"
        , style "padding" "6px 10px"
        , style "cursor" "pointer"
        , style "text-align" "left"
        , style "color" "var(--text-primary)"
        , style "font-size" "12px"
        , style "display" "flex"
        , style "justify-content" "space-between"
        , style "align-items" "center"
        , style "gap" "8px"
        ]
        [ span [ style "flex" "1", style "min-width" "0", style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ] [ text r.name ]
        , span [ style "color" "#22c55e", style "font-weight" "600", style "font-size" "11px", style "white-space" "nowrap" ]
            [ text (fixed4 r.lat ++ ", " ++ fixed4 r.lon) ]
        ]


nestBox : Model -> Html Msg
nestBox model =
    let
        connected =
            model.nest |> Maybe.map .connected |> Maybe.withDefault False
    in
    div [ style "margin-top" "12px", style "border-top" "1px solid var(--border)", style "padding-top" "10px" ]
        [ div [ style "display" "flex", style "align-items" "center", style "gap" "10px", style "margin-bottom" "8px" ]
            [ span
                [ testid "nest-status-badge"
                , style "font-size" "12px"
                , style "font-weight" "600"
                , style "padding" "3px 10px"
                , style "border-radius" "999px"
                , style "background" (ifElse connected "rgba(34,197,94,0.12)" "rgba(148,163,184,0.15)")
                , style "color" (ifElse connected "#22c55e" "var(--text-secondary)")
                ]
                [ text
                    (if connected then
                        "Connected — " ++ String.fromInt (model.nest |> Maybe.andThen .deviceCount |> Maybe.withDefault 0) ++ " camera(s)"

                     else
                        "Not connected"
                    )
                ]
            , button
                [ testid "nest-connect-btn"
                , class "dm-btn dm-btn-sm dm-btn-primary"
                , A.disabled (model.nestBusy || get "nest_client_id" model.values == "" || get "nest_client_secret" model.values == "" || get "nest_project_id" model.values == "")
                , onClick NestConnect
                ]
                [ text "Connect Google Account" ]
            ]
        , span [ style "font-size" "11px", style "color" "var(--text-secondary)", style "display" "block", style "margin-bottom" "6px" ]
            [ text "After approving, Google redirects to a localhost URL that may fail to load — copy that full URL from the browser's address bar and paste it here:" ]
        , div [ style "display" "flex", style "gap" "6px" ]
            [ input
                [ testid "nest-paste-url"
                , class "dm-input"
                , type_ "text"
                , value model.nestPaste
                , placeholder "http://localhost:3001/api/nest/oauth/callback?code=..."
                , onInput NestPaste
                , style "flex" "1"
                , style "font-size" "12px"
                ]
                []
            , button
                [ testid "nest-exchange-btn"
                , class "dm-btn dm-btn-sm"
                , A.disabled (model.nestBusy || String.trim model.nestPaste == "")
                , onClick NestExchange
                ]
                [ text "Finish connection" ]
            ]
        ]
