module Pages.Library.Helpers exposing
    ( SnippetPart(..)
    , categories
    , categoryIcon
    , docKinds
    , effectiveEngine
    , formatSize
    , longRequest
    , snippetParts
    )

{-| Pure helpers of the Offgrid Library page (unit-tested).
-}

import Http
import Json.Decode as D


categories : List String
categories =
    [ "inverter", "charge_controller", "battery", "power_station", "panel", "breaker", "ac", "other" ]


docKinds : List String
docKinds =
    [ "manual", "datasheet", "wiring", "warranty", "receipt", "service-photo", "other" ]


categoryIcon : String -> String
categoryIcon c =
    case c of
        "inverter" ->
            "⚡"

        "charge_controller" ->
            "🎛️"

        "battery" ->
            "🔋"

        "power_station" ->
            "🔌"

        "panel" ->
            "☀️"

        "breaker" ->
            "🛡️"

        "ac" ->
            "❄️"

        "other" ->
            "📦"

        _ ->
            ""


{-| `10_400_000` → "9.9 MB"; small files in KB (at least 1).
-}
formatSize : Int -> String
formatSize b =
    if b >= 1024 * 1024 then
        toFixed1 (toFloat b / 1024 / 1024) ++ " MB"

    else
        String.fromInt (max 1 (round (toFloat b / 1024))) ++ " KB"


toFixed1 : Float -> String
toFixed1 x =
    let
        tenths =
            round (x * 10)
    in
    String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths)


type SnippetPart
    = Plain String
    | Marked String


{-| FTS snippets mark matches with \\u0002…\\u0003.
-}
snippetParts : String -> List SnippetPart
snippetParts text =
    String.split "\u{0002}" text
        |> List.indexedMap
            (\i chunk ->
                if i == 0 then
                    [ Plain chunk ]

                else
                    case String.split "\u{0003}" chunk of
                        marked :: rest ->
                            Marked marked :: [ Plain (String.join "\u{0003}" rest) ]

                        [] ->
                            [ Plain chunk ]
            )
        |> List.concat
        |> List.filter
            (\p ->
                case p of
                    Plain s ->
                        s /= ""

                    Marked _ ->
                        True
            )


{-| Which engine answers: the user's pick, else the Settings default; Local
only when the local model is usable (otherwise Claude answers).
-}
effectiveEngine : Maybe String -> Maybe String -> Bool -> ( String, String )
effectiveEngine choice default ollamaDown =
    let
        wanted =
            case choice of
                Just c ->
                    c

                Nothing ->
                    Maybe.withDefault "claude" default
    in
    ( wanted
    , if wanted == "ollama" && ollamaDown then
        "claude"

      else
        wanted
    )


{-| Like Api.request, with a long timeout (a local model takes minutes) and the server's `{error}`.
-}
longRequest : String -> String -> Http.Body -> D.Decoder a -> (Result Http.Error a -> msg) -> Cmd msg
longRequest method url body decoder toMsg =
    Http.request
        { method = method
        , headers = []
        , url = url
        , body = body
        , expect =
            Http.expectStringResponse toMsg
                (\resp ->
                    case resp of
                        Http.GoodStatus_ _ text ->
                            D.decodeString decoder
                                (if String.isEmpty (String.trim text) then
                                    "null"

                                 else
                                    text
                                )
                                |> Result.mapError (D.errorToString >> Http.BadBody)

                        Http.BadStatus_ meta text ->
                            case D.decodeString (D.field "error" D.string) text of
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
        , timeout = Just 600000
        , tracker = Nothing
        }
