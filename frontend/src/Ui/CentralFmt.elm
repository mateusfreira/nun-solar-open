module Ui.CentralFmt exposing (jsNum, maybeOr, pad2, rnd, toFixed)

{-| Small number formatters matching the JavaScript ones the original pages use
(`Math.round`, `Number.prototype.toFixed`, template-literal numbers).
-}


{-| `x.toFixed(d)`
-}
toFixed : Int -> Float -> String
toFixed d x =
    let
        p =
            10 ^ d

        n =
            round (abs x * toFloat p)

        sign =
            if x < 0 && n /= 0 then
                "-"

            else
                ""
    in
    if d <= 0 then
        sign ++ String.fromInt n

    else
        sign ++ String.fromInt (n // p) ++ "." ++ String.padLeft d '0' (String.fromInt (modBy p n))


{-| `String(Math.round(x))`
-}
rnd : Float -> String
rnd x =
    String.fromInt (round x)


{-| `${x}` for a JS number.
-}
jsNum : Float -> String
jsNum x =
    if isNaN x then
        "NaN"

    else
        String.fromFloat x


pad2 : Int -> String
pad2 n =
    String.padLeft 2 '0' (String.fromInt n)


maybeOr : Maybe a -> Maybe a -> Maybe a
maybeOr fallback m =
    case m of
        Just _ ->
            m

        Nothing ->
            fallback
