module Pages.Tv.Words exposing (RuntimeAnswer, T, describe, pct, plain, runtimeWords, srneFaultName, when)

{-| The words the Energy Flow page and the TV dashboard both use, so the two
screens never disagree (React energyflow/sentence.ts, srne-fault-text.ts).
-}

import Pages.Tv.Clock as Clock
import Pages.Tv.Flow as Flow exposing (BatteryState(..), FlowModel, SrneFault)
import Pages.Tv.Storage as Storage exposing (StorageRuntime)
import Time exposing (Zone)


type alias T =
    String -> List ( String, String ) -> String


{-| Icons are drawn on the TV; the shared texts carry ⚠/✓ glyphs that TV fonts often cannot show.
-}
plain : String -> String
plain s =
    if String.startsWith "⚠" s || String.startsWith "✓" s then
        String.trimLeft (String.dropLeft 1 s)

    else
        s


pct : Maybe Float -> String
pct v =
    case v of
        Just x ->
            String.fromInt (round x) ++ "%"

        Nothing ->
            "—"


when : T -> Bool -> Zone -> Int -> Int -> String
when t pt zone ts now =
    let
        day =
            if Clock.sameDay zone ts now then
                t "energyflow.time.today" []

            else if Clock.sameDay zone ts (now + 86400000) then
                t "energyflow.time.tomorrow" []

            else if abs (now - ts) > 6 * 86400000 then
                Clock.dayMonthShort pt zone ts

            else
                Clock.weekdayLong pt zone ts
    in
    day ++ " " ++ Clock.timeShort pt zone ts


{-| One sentence saying what the system is doing right now.
-}
describe : T -> FlowModel -> StorageRuntime -> Int -> String
describe t m s now =
    let
        sun =
            m.sunToFelicity + m.sunToSrne

        soc =
            pct
                (case s.main |> Maybe.andThen .socPct of
                    Just x ->
                        Just x

                    Nothing ->
                        m.felicity.soc
                )

        parts =
            [ if sun > 20 then
                Just (t "energyflow.sentence.sun" [ ( "w", Flow.fmt sun ) ])

              else
                Just (t "energyflow.sentence.nosun" [])
            , case m.felicity.batteryState of
                Discharging ->
                    Just (t "energyflow.sentence.onBattery" [ ( "soc", soc ) ])

                Charging ->
                    Just (t "energyflow.sentence.charging" [ ( "soc", soc ) ])

                Idle ->
                    Nothing
            , if m.ecoflow.batteryState == Discharging then
                Just (t "energyflow.sentence.ecoDischarging" [])

              else
                Nothing
            , if m.felicityToPlug24 > Flow.idleWatts then
                Just (t "energyflow.sentence.charging24" [])

              else
                Nothing
            ]

        line =
            String.join " · " (List.filterMap identity parts) ++ "."
    in
    case s.sim of
        Just sim ->
            line
                ++ " "
                ++ (case sim.houseOutAt of
                        Just out ->
                            t "energyflow.sentence.lasts" [ ( "d", Storage.fmtDuration (out - now) ) ]

                        Nothing ->
                            t "energyflow.sentence.enough" []
                   )

        Nothing ->
            line


type alias RuntimeAnswer =
    { big : String, small : String, ok : Bool }


{-| "How long can we last?" for the house and for the network; Nothing while the usage profile is still loading.
-}
runtimeWords : T -> Bool -> Zone -> StorageRuntime -> Int -> Maybe { house : RuntimeAnswer, network : RuntimeAnswer }
runtimeWords t pt zone s now =
    s.sim
        |> Maybe.map
            (\sim ->
                let
                    days =
                        String.fromFloat (toFloat sim.hours / 24)

                    house =
                        case sim.houseOutAt of
                            Just out ->
                                { big = t "energyflow.runtime.until" [ ( "when", when t pt zone out now ) ]
                                , small = t "energyflow.runtime.fromNow" [ ( "d", Storage.fmtDuration (out - now) ) ]
                                , ok = False
                                }

                            Nothing ->
                                { big = t "energyflow.runtime.wontRunOut" []
                                , small =
                                    case sim.mainFullAt of
                                        Just full ->
                                            t "energyflow.runtime.fullAgain" [ ( "when", when t pt zone full now ) ]

                                        Nothing ->
                                            t "energyflow.runtime.notInDays" [ ( "n", days ) ]
                                , ok = True
                                }

                    network =
                        case sim.networkOutAt of
                            Just out ->
                                { big = t "energyflow.runtime.until" [ ( "when", when t pt zone out now ) ]
                                , small = t "energyflow.runtime.fromNow" [ ( "d", Storage.fmtDuration (out - now) ) ]
                                , ok = False
                                }

                            Nothing ->
                                { big = t "energyflow.runtime.wontRunOut" []
                                , small =
                                    if sim.houseOutAt /= Nothing then
                                        t "energyflow.runtime.networkKeepsGoing" []

                                    else
                                        t "energyflow.runtime.notInDays" [ ( "n", days ) ]
                                , ok = True
                                }
                in
                { house = house, network = network }
            )


{-| Human name of one SRNE fault bit (falls back to "Fault bit N" for bits the app doesn't name).
-}
srneFaultName : T -> SrneFault -> String
srneFaultName t f =
    let
        key =
            "energyflow.srneFault.code." ++ f.key

        s =
            t key []
    in
    if s == key then
        t "energyflow.srneFault.code.unknown" [ ( "bit", String.fromInt f.bit ) ]

    else
        s
