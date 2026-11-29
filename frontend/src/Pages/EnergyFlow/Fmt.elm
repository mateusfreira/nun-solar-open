module Pages.EnergyFlow.Fmt exposing (fmtAgo, fmtDuration, jsNum, kwh, pct, signed, toFixed, watts)

{-| Number formatting shared by the Energy Flow page, with JavaScript's
`toFixed` / `Math.round` behaviour so the texts match the original dashboard.
-}


{-| `x.toFixed(d)`.
-}
toFixed : Int -> Float -> String
toFixed d x =
    if isNaN x || isInfinite x then
        String.fromFloat x

    else
        let
            neg =
                x < 0

            p =
                10 ^ d

            n =
                round (abs x * toFloat p)

            intPart =
                n // p

            frac =
                modBy p n

            body =
                if d == 0 then
                    String.fromInt intPart

                else
                    String.fromInt intPart ++ "." ++ String.padLeft d '0' (String.fromInt frac)
        in
        if neg then
            "-" ++ body

        else
            body


{-| A number the way JavaScript prints it in a template string (`${n}`).
-}
jsNum : Float -> String
jsNum x =
    if x == toFloat (round x) && abs x < 1.0e15 then
        String.fromInt (round x)

    else
        String.fromFloat x


{-| "850 W" / "1.2 kW"
-}
watts : Float -> String
watts w =
    if abs w >= 1000 then
        toFixed 1 (w / 1000) ++ " kW"

    else
        String.fromInt (round w) ++ " W"


pct : Maybe Float -> String
pct v =
    case v of
        Nothing ->
            "—"

        Just x ->
            String.fromInt (round x) ++ "%"


kwh : Float -> String
kwh wh =
    toFixed 1 (wh / 1000) ++ " kWh"


{-| "under 1 h", "5 h", "2 d 3 h"
-}
fmtDuration : Int -> String
fmtDuration ms =
    let
        h =
            max 0 (round (toFloat ms / 3600000))
    in
    if h < 1 then
        "under 1 h"

    else if h < 24 then
        String.fromInt h ++ " h"

    else
        let
            d =
                h // 24

            r =
                modBy 24 h
        in
        if r > 0 then
            String.fromInt d ++ " d " ++ String.fromInt r ++ " h"

        else
            String.fromInt d ++ " d"


{-| "40 s", "12 min", "3 h": how long ago something was read.
-}
fmtAgo : Int -> String
fmtAgo ms =
    let
        s =
            max 0 (round (toFloat ms / 1000))
    in
    if s < 90 then
        String.fromInt s ++ " s"

    else
        let
            mins =
                round (toFloat s / 60)
        in
        if mins < 90 then
            String.fromInt mins ++ " min"

        else
            String.fromInt (round (toFloat mins / 60)) ++ " h"


{-| "+1.5", "−10.0", "0.0" (typographic minus).
-}
signed : Int -> Float -> String
signed d n =
    (if n > 0 then
        "+"

     else if n < 0 then
        "−"

     else
        ""
    )
        ++ toFixed d (abs n)
