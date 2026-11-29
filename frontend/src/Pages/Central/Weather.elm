module Pages.Central.Weather exposing (Current, Storm, Weather, decoder, stormLabel, weatherIcon)

{-| The weather snapshot for the Central Dashboard's Weather gadget: the
/api/forecast/weather contract distilled to what the gadget renders
(port of useWeather.ts). `Nothing` from the decoder = forecast unavailable.
-}

import Json.Decode as D


type alias Current =
    { temperature : Float
    , cloudCover : Float
    , weathercode : Int
    }


type alias Storm =
    { severity : Int, label : String, color : String }


type alias Weather =
    { current : Maybe Current
    , sunrise : Maybe String
    , sunset : Maybe String
    , rain24h : Float
    , storm : Maybe Storm
    }


weatherIcon : Int -> String
weatherIcon code =
    if code <= 1 then
        "☀️"

    else if code <= 3 then
        "⛅"

    else if code <= 48 then
        "☁️"

    else if code <= 67 then
        "🌧️"

    else if code <= 77 then
        "❄️"

    else if code <= 82 then
        "🌧️"

    else
        "⚡"


stormLabel : Int -> Storm
stormLabel sev =
    if sev >= 4 then
        Storm sev "Severe Storm" "#ef4444"

    else if sev >= 3 then
        Storm sev "Storm Warning" "#f59e0b"

    else if sev >= 2 then
        Storm sev "Heavy Weather" "#eab308"

    else if sev >= 1 then
        Storm sev "Light Rain" "#3b82f6"

    else
        Storm sev "Clear" "#22c55e"


numList : D.Decoder (List Float)
numList =
    D.list (D.oneOf [ D.float, D.null 0 ])


optField : String -> D.Decoder a -> D.Decoder (Maybe a)
optField name d =
    D.oneOf [ D.field name (D.nullable d), D.succeed Nothing ]


at : Int -> List a -> Maybe a
at i l =
    List.drop i l |> List.head


build : Maybe Current -> Maybe ( Maybe String, Maybe String ) -> Maybe { codes : Maybe (List Float), precip : Maybe (List Float), wind : Maybe (List Float), times : Maybe (List String) } -> Weather
build current daily hourly =
    let
        h =
            Maybe.withDefault { codes = Nothing, precip = Nothing, wind = Nothing, times = Nothing } hourly

        precip =
            Maybe.withDefault [] h.precip

        rain24h =
            List.take 24 precip |> List.sum

        storm =
            case ( h.codes, h.times ) of
                ( Just codes, Just _ ) ->
                    let
                        sevAt i c =
                            let
                                code =
                                    round c

                                p =
                                    at i precip |> Maybe.withDefault 0

                                wd =
                                    h.wind |> Maybe.andThen (at i) |> Maybe.withDefault 0
                            in
                            if List.member code [ 95, 96, 99 ] then
                                4

                            else if List.member code [ 65, 67, 75, 77, 82 ] then
                                3

                            else if p > 5 || wd > 60 then
                                2

                            else if p > 1 then
                                1

                            else
                                0
                    in
                    Just (stormLabel (List.take 72 codes |> List.indexedMap sevAt |> List.maximum |> Maybe.withDefault 0))

                _ ->
                    Nothing
    in
    { current = current
    , sunrise = daily |> Maybe.andThen Tuple.first
    , sunset = daily |> Maybe.andThen Tuple.second
    , rain24h = rain24h
    , storm = storm
    }


decoder : D.Decoder (Maybe Weather)
decoder =
    D.oneOf
        [ D.field "weather"
            (D.nullable
                (D.map3 build
                    (optField "current"
                        (D.map3 Current
                            (D.field "temperature_2m" D.float)
                            (D.oneOf [ D.field "cloud_cover" D.float, D.succeed 0 ])
                            (D.oneOf [ D.field "weathercode" (D.map round D.float), D.succeed 0 ])
                        )
                    )
                    (optField "daily"
                        (D.map2 Tuple.pair
                            (D.oneOf [ D.field "sunrise" (D.list D.string) |> D.map List.head, D.succeed Nothing ])
                            (D.oneOf [ D.field "sunset" (D.list D.string) |> D.map List.head, D.succeed Nothing ])
                        )
                    )
                    (optField "hourly"
                        (D.map4 (\c p wd t -> { codes = c, precip = p, wind = wd, times = t })
                            (optField "weathercode" numList)
                            (optField "precipitation" numList)
                            (optField "wind_speed_10m" numList)
                            (optField "time" (D.list D.string))
                        )
                    )
                )
            )
        , D.succeed Nothing
        ]
