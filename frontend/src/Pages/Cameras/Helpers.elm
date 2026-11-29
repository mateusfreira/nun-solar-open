module Pages.Cameras.Helpers exposing
    ( CameraEvent
    , defaultEggPrompt
    , eventDecoder
    , eventLabel
    , slug
    , timeAgo
    )

{-| Pure helpers of the Cameras page (unit-tested).
-}

import Dict
import Json.Decode as D


type alias CameraEvent =
    { id : String
    , deviceId : String
    , eventType : String
    , timestamp : Int
    , mediaType : Maybe String
    , mediaPath : Maybe String
    , counterName : Maybe String
    , value : Maybe String
    , published : Maybe Bool
    }


eventDecoder : D.Decoder CameraEvent
eventDecoder =
    let
        opt f dec =
            D.oneOf [ D.field f (D.nullable dec), D.succeed Nothing ]

        meta f dec =
            D.oneOf [ D.at [ "metadata", f ] (D.nullable dec), D.succeed Nothing ]

        number =
            D.oneOf [ D.map String.fromFloat D.float, D.string ]
    in
    D.map8 (\id dev et ts mt mp ( cn, v ) pub -> CameraEvent id dev et ts mt mp cn v pub)
        (D.field "id" D.string)
        (D.oneOf [ D.field "deviceId" D.string, D.succeed "" ])
        (D.oneOf [ D.field "eventType" D.string, D.succeed "" ])
        (D.oneOf [ D.field "timestamp" D.int, D.map round (D.field "timestamp" D.float), D.succeed 0 ])
        (opt "mediaType" D.string)
        (opt "mediaPath" D.string)
        (D.map2 Tuple.pair (meta "counterName" D.string) (meta "value" number))
        (meta "published" D.bool)


labels : Dict.Dict String String
labels =
    Dict.fromList
        [ ( "sdm.devices.events.CameraMotion.Motion", "Motion" )
        , ( "sdm.devices.events.CameraPerson.Person", "Person" )
        , ( "sdm.devices.events.DoorbellChime.Chime", "Doorbell" )
        , ( "sdm.devices.events.CameraSound.Sound", "Sound" )
        , ( "sdm.devices.events.CameraClipPreview.ClipPreview", "Clip" )
        , ( "onvif.motion", "Motion" )
        , ( "onvif.person", "Person" )
        ]


{-| Human label for an activity-feed entry; counter runs show the answer.
-}
eventLabel : CameraEvent -> String
eventLabel ev =
    if String.startsWith "counter." ev.eventType then
        Maybe.withDefault (String.dropLeft 8 ev.eventType) ev.counterName
            ++ ": "
            ++ Maybe.withDefault "?" ev.value
            ++ (if ev.published == Just False then
                    " (unpublished)"

                else
                    ""
               )

    else
        Dict.get ev.eventType labels |> Maybe.withDefault "Event"


timeAgo : Int -> Int -> String
timeAgo now ts =
    let
        mins =
            round (toFloat (now - ts) / 60000)
    in
    if mins < 1 then
        "just now"

    else if mins < 60 then
        String.fromInt mins ++ "m ago"

    else if mins // 60 < 24 then
        String.fromInt (mins // 60) ++ "h ago"

    else
        String.fromInt (mins // 60 // 24) ++ "d ago"


defaultEggPrompt : String
defaultEggPrompt =
    "How many chicken eggs are visible in this nest box? Count every egg you can see, including partially visible ones. Ignore shavings, feathers and chickens."


foldChar : Char -> Char
foldChar c =
    case c of
        'à' ->
            'a'

        'á' ->
            'a'

        'â' ->
            'a'

        'ã' ->
            'a'

        'ä' ->
            'a'

        'ç' ->
            'c'

        'è' ->
            'e'

        'é' ->
            'e'

        'ê' ->
            'e'

        'ë' ->
            'e'

        'ì' ->
            'i'

        'í' ->
            'i'

        'î' ->
            'i'

        'ï' ->
            'i'

        'ñ' ->
            'n'

        'ò' ->
            'o'

        'ó' ->
            'o'

        'ô' ->
            'o'

        'õ' ->
            'o'

        'ö' ->
            'o'

        'ù' ->
            'u'

        'ú' ->
            'u'

        'û' ->
            'u'

        'ü' ->
            'u'

        _ ->
            c


{-| Metric name from a counter name: "🥚 Egg count" → "egg_count".
-}
slug : String -> String
slug name =
    let
        mapped =
            name
                |> String.toLower
                |> String.map foldChar
                |> String.toList
                |> List.map
                    (\c ->
                        if Char.isLower c || Char.isDigit c then
                            c

                        else
                            '_'
                    )
                |> String.fromList

        collapsed =
            mapped
                |> String.split "_"
                |> List.filter ((/=) "")
                |> String.join "_"

        dropLeadingNonLetters s =
            case String.uncons s of
                Just ( c, rest ) ->
                    if Char.isLower c then
                        s

                    else
                        dropLeadingNonLetters rest

                Nothing ->
                    ""
    in
    collapsed |> dropLeadingNonLetters |> String.left 40
