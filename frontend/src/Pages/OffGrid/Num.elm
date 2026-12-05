module Pages.OffGrid.Num exposing (Kind(..), parse)

{-| Read a number the way people type it, in Brazil or abroad.

    parse Amount "13.872" == Just 13872 -- Brazilian thousands

    parse Amount "13.872,50" == Just 13872.5

    parse Amount "R$ 1,234.50" == Just 1234.5

    parse Amount "2,6" == Just 2.6

    parse Fine "0.872" == Just 0.872 -- a tariff: a single separator is always the decimal

-}


type Kind
    = Amount -- money, kWh, watts: "13.872" or "13,872" is thirteen thousand
    | Fine -- tariffs, kWh of a battery, m² of a panel: "1.035" is one point zero three five


parse : Kind -> String -> Maybe Float
parse kind input =
    let
        cleaned =
            String.filter (\c -> Char.isDigit c || c == '.' || c == ',' || c == '-') input

        dots =
            List.length (String.indexes "." cleaned)

        commas =
            List.length (String.indexes "," cleaned)

        lastIndex sep =
            String.indexes sep cleaned |> List.reverse |> List.head |> Maybe.withDefault -1
    in
    if not (String.any Char.isDigit cleaned) then
        Nothing

    else if dots > 0 && commas > 0 then
        -- both: the last one is the decimal separator
        if lastIndex "," > lastIndex "." then
            groups "." (String.replace "," "." (String.replace "." "" cleaned)) cleaned "." ","

        else
            groups "," (String.replace "," "" cleaned) cleaned "," "."

    else if dots + commas == 0 then
        String.toFloat cleaned

    else
        let
            sep =
                if dots > 0 then
                    "."

                else
                    ","
        in
        if dots + commas > 1 then
            -- "1.234.567": only thousands
            if thousandGroups (String.split sep cleaned) then
                String.toFloat (String.replace sep "" cleaned)

            else
                Nothing

        else
            case String.split sep cleaned of
                [ int, frac ] ->
                    if kind == Amount && String.length frac == 3 && looksLikeThousands int then
                        String.toFloat (int ++ frac)

                    else
                        String.toFloat ((if int == "" || int == "-" then int ++ "0" else int) ++ "." ++ frac)

                _ ->
                    Nothing


{-| With both separators, the thousands groups must have 3 digits ("1.23,5" is a typo).
-}
groups : String -> String -> String -> String -> String -> Maybe Float
groups _ normalised original thou dec =
    let
        intPart =
            String.split dec original |> List.head |> Maybe.withDefault ""
    in
    if List.length (String.indexes dec original) == 1 && thousandGroups (String.split thou intPart) then
        String.toFloat normalised

    else
        Nothing


thousandGroups : List String -> Bool
thousandGroups parts =
    case parts of
        first :: rest ->
            looksLikeThousands first && List.all (\g -> String.length g == 3) rest

        [] ->
            False


looksLikeThousands : String -> Bool
looksLikeThousands int =
    let
        digits =
            String.filter Char.isDigit int
    in
    String.length digits >= 1 && String.length digits <= 3 && not (String.startsWith "0" digits)
