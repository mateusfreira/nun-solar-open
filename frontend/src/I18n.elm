module I18n exposing (I18n, Locale(..), decoder, format, init, localeCode, localeFromCode, setLocale, t, tv)

{-| Translations: the same `en` / `pt-BR` dictionaries as the original
dashboard, passed in as flags. A missing key falls back to English, then to
the key itself.
-}

import Dict exposing (Dict)
import Json.Decode as D


type Locale
    = En
    | PtBR


type alias I18n =
    { locale : Locale
    , en : Dict String String
    , pt : Dict String String
    }


decoder : D.Decoder ( Dict String String, Dict String String )
decoder =
    D.map2 Tuple.pair
        (D.field "en" (D.dict D.string))
        (D.field "pt-BR" (D.dict D.string))


localeCode : Locale -> String
localeCode l =
    case l of
        En ->
            "en"

        PtBR ->
            "pt-BR"


localeFromCode : String -> Maybe Locale
localeFromCode s =
    case s of
        "en" ->
            Just En

        "pt-BR" ->
            Just PtBR

        _ ->
            Nothing


{-| Stored choice, else the browser language, else English.
-}
init : Maybe String -> String -> ( Dict String String, Dict String String ) -> I18n
init stored navigatorLang ( en, pt ) =
    let
        locale =
            case stored |> Maybe.andThen localeFromCode of
                Just l ->
                    l

                Nothing ->
                    if String.startsWith "pt" (String.toLower navigatorLang) then
                        PtBR

                    else
                        En
    in
    { locale = locale, en = en, pt = pt }


setLocale : Locale -> I18n -> I18n
setLocale l i =
    { i | locale = l }


t : I18n -> String -> String
t i key =
    tv i key []


{-| With `{name}` placeholders.
-}
tv : I18n -> String -> List ( String, String ) -> String
tv i key vars =
    let
        dict =
            case i.locale of
                En ->
                    i.en

                PtBR ->
                    i.pt
    in
    case Dict.get key dict of
        Just tpl ->
            format tpl vars

        Nothing ->
            case Dict.get key i.en of
                Just tpl ->
                    format tpl vars

                Nothing ->
                    key


format : String -> List ( String, String ) -> String
format tpl vars =
    List.foldl (\( k, v ) acc -> String.replace ("{" ++ k ++ "}") v acc) tpl vars
