module Pages.Central.AcPresets exposing
    ( Preset
    , settingsKey
    , tempMax
    , tempMin
    , clampTemp
    , parseTemp
    , parsePresets
    , encodePresets
    , isEditorValid
    )

{-| Temperature presets shared by every AC (setting `ac_presets`, a JSON
string of `[{name, temp}]`) and the typed-value rules: the same parsing as the
original dashboard's `ac-presets.ts`.
-}

import Json.Decode as D
import Json.Encode as E


type alias Preset =
    { name : String, temp : Int }


settingsKey : String
settingsKey =
    "ac_presets"


tempMin : Int
tempMin =
    16


tempMax : Int
tempMax =
    31


{-| Round to a whole degree, within what the ACs accept.
-}
clampTemp : Float -> Int
clampTemp v =
    min tempMax (max tempMin (round v))


{-| A typed value ("22", "21,6") → a whole degree in range, or Nothing.
-}
parseTemp : String -> Maybe Int
parseTemp text =
    let
        s =
            String.trim text
    in
    if s == "" then
        Nothing

    else
        case String.toFloat (replaceFirstComma s) of
            Just n ->
                if isNaN n || isInfinite n || n < toFloat tempMin || n > toFloat tempMax then
                    Nothing

                else
                    Just (round n)

            Nothing ->
                Nothing


replaceFirstComma : String -> String
replaceFirstComma s =
    case String.indexes "," s of
        i :: _ ->
            String.left i s ++ "." ++ String.dropLeft (i + 1) s

        [] ->
            s


{-| Stored presets, or the defaults when none are stored or the value is broken.
-}
parsePresets : Maybe String -> List Preset -> List Preset
parsePresets raw defaults =
    case raw of
        Nothing ->
            defaults

        Just "" ->
            defaults

        Just json ->
            case D.decodeString (D.list (D.maybe entry)) json of
                Ok list ->
                    case List.filterMap identity list of
                        [] ->
                            defaults

                        ok ->
                            ok

                Err _ ->
                    defaults


entry : D.Decoder Preset
entry =
    D.map2 Tuple.pair (D.field "name" D.string) (D.field "temp" number)
        |> D.andThen
            (\( name, temp ) ->
                if String.trim name == "" || isNaN temp || isInfinite temp then
                    D.fail "bad preset"

                else
                    D.succeed { name = String.trim name, temp = clampTemp temp }
            )


{-| A number, or a numeric string (as JS `Number()` reads it).
-}
number : D.Decoder Float
number =
    D.oneOf
        [ D.float
        , D.string
            |> D.andThen
                (\s ->
                    if String.trim s == "" then
                        D.succeed 0

                    else
                        case String.toFloat (String.trim s) of
                            Just n ->
                                D.succeed n

                            Nothing ->
                                D.fail "not a number"
                )
        ]


{-| The value saved in the `ac_presets` setting.
-}
encodePresets : List Preset -> String
encodePresets presets =
    E.encode 0
        (E.list
            (\p -> E.object [ ( "name", E.string (String.trim p.name) ), ( "temp", E.int (clampTemp (toFloat p.temp)) ) ])
            presets
        )


{-| Editor rows (name + typed temperature) can be saved.
-}
isEditorValid : List { name : String, temp : String } -> Bool
isEditorValid rows =
    not (List.isEmpty rows) && List.all (\r -> String.trim r.name /= "" && parseTemp r.temp /= Nothing) rows
