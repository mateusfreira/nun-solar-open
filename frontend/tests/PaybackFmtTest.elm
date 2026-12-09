module PaybackFmtTest exposing (suite)

import Expect
import I18n exposing (Locale(..))
import Pages.Payback.Fmt as Fmt exposing (Group(..), RangeKey(..), Unit(..))
import Test exposing (Test, describe, test)
import Time


suite : Test
suite =
    describe "Payback.Fmt"
        [ test "money is Brazilian, always two decimals, with the currency of the settings" <|
            \_ ->
                [ Fmt.money "R$" 14000, Fmt.money "R$" 0.85, Fmt.money "R$" 1234567.891, Fmt.money "R$" 0, Fmt.money "€" 999.995, Fmt.money "R$" -12.5, Fmt.money "R$" -0.001 ]
                    |> Expect.equal [ "R$ 14.000,00", "R$ 0,85", "R$ 1.234.567,89", "R$ 0,00", "€ 1.000,00", "R$ -12,50", "R$ 0,00" ]
        , test "kWh: whole from 100 on, one decimal below" <|
            \_ ->
                [ Fmt.kwhText 600, Fmt.kwhText 11176.4, Fmt.kwhText 20, Fmt.kwhText 99.94, Fmt.kwhText 0 ]
                    |> Expect.equal [ "600 kWh", "11.176 kWh", "20.0 kWh", "99.9 kWh", "0.0 kWh" ]
        , test "dates follow the language, without leading zeros in English" <|
            \_ ->
                [ Fmt.fmtDate En (Just "2027-06-10"), Fmt.fmtDate PtBR (Just "2027-06-10"), Fmt.fmtDate En (Just "2026-01-01"), Fmt.fmtDate PtBR Nothing, Fmt.fmtDate En (Just "soon") ]
                    |> Expect.equal [ "6/10/2027", "10/06/2027", "1/1/2026", "—", "soon" ]
        , test "days before a date cross months, years and leap days" <|
            \_ ->
                [ Fmt.daysBefore 29 "2026-12-09", Fmt.daysBefore 6 "2026-01-03", Fmt.daysBefore 1 "2028-03-01", Fmt.daysBefore 364 "2026-12-09", Fmt.daysBefore 0 "2026-12-09", Fmt.daysBefore 3 "" ]
                    |> Expect.equal [ "2026-11-10", "2025-12-28", "2028-02-29", "2025-12-10", "2026-12-09", "" ]
        , test "today is the date where the browser is, not in UTC" <|
            \_ ->
                let
                    -- 2026-12-10T01:30:00Z
                    now =
                        Time.millisToPosix 1796866200000
                in
                ( Fmt.localDate Time.utc now, Fmt.localDate (Time.customZone (-3 * 60) []) now )
                    |> Expect.equal ( "2026-12-10", "2026-12-09" )
        , test "each range asks the server for its window" <|
            \_ ->
                let
                    ask r =
                        Fmt.query (Fmt.rangeWindow r "2026-12-09" ( "2026-03-01", "2026-03-10" ))
                in
                List.map ask Fmt.rangeKeys
                    |> Expect.equal
                        [ "/api/payback?from=2026-12-03"
                        , "/api/payback?from=2026-11-10"
                        , "/api/payback?from=2026-09-11"
                        , "/api/payback?from=2025-12-10"
                        , "/api/payback?from=2000-01-01"
                        , "/api/payback?from=2026-03-01&to=2026-03-10"
                        ]
        , test "yield: decimal comma like the money, more decimals the smaller the rate" <|
            \_ ->
                [ Fmt.pct 1.4086, Fmt.pct 0.04695, Fmt.pct 17.138, Fmt.pct 0, Fmt.pct 0.0004, Fmt.pct 100, Fmt.pct 1234.56, Fmt.pct 0.5, Fmt.pct -2.5 ]
                    |> Expect.equal [ "1,41%", "0,047%", "17,1%", "0%", "0%", "100,0%", "1.234,6%", "0,500%", "-2,50%" ]
        , test "by day every day is a bar; by month the days of a month add up, yields too" <|
            \_ ->
                let
                    days =
                        [ { date = "2026-01-30", kwh = 10, value = 12, pct = 0.5 }
                        , { date = "2026-01-31", kwh = 20, value = 24, pct = 1 }
                        , { date = "2026-02-01", kwh = 5, value = 6, pct = 0.25 }
                        , { date = "2026-03-15", kwh = 1, value = 2, pct = 0.125 }
                        , { date = "2026-03-16", kwh = 1, value = 2, pct = 0.125 }
                        , { date = "2026-03-17", kwh = 2, value = 4, pct = 0.25 }
                        ]
                in
                ( Fmt.bars ByDay days |> List.map (\b -> ( b.key, b.days, b.pct ))
                , Fmt.bars ByMonth days
                , Fmt.bars ByMonth []
                )
                    |> Expect.equal
                        ( [ ( "2026-01-30", 1, 0.5 ), ( "2026-01-31", 1, 1 ), ( "2026-02-01", 1, 0.25 ), ( "2026-03-15", 1, 0.125 ), ( "2026-03-16", 1, 0.125 ), ( "2026-03-17", 1, 0.25 ) ]
                        , [ { key = "2026-01", days = 2, kwh = 30, value = 36, pct = 1.5 }
                          , { key = "2026-02", days = 1, kwh = 5, value = 6, pct = 0.25 }
                          , { key = "2026-03", days = 3, kwh = 4, value = 8, pct = 0.5 }
                          ]
                        , []
                        )
        , test "a bar is named by its day or by its month, in the language's order" <|
            \_ ->
                [ Fmt.barLabel En "2026-03-14", Fmt.barLabel PtBR "2026-03-14", Fmt.barLabel En "2026-03", Fmt.barLabel PtBR "2026-03", Fmt.barLabel En "2026-12", Fmt.barLabel En "month-x" ]
                    |> Expect.equal [ "3/14/2026", "14/03/2026", "3/2026", "03/2026", "12/2026", "month-x" ]
        , test "under a bar the name is short: the day without the year, the month with two digits of it" <|
            \_ ->
                [ Fmt.barShort En "2026-03-14", Fmt.barShort PtBR "2026-03-14", Fmt.barShort En "2026-03", Fmt.barShort PtBR "2026-03", Fmt.barShort PtBR "2026-12", Fmt.barShort En "x" ]
                    |> Expect.equal [ "3/14", "14/03", "3/26", "03/26", "12/26", "x" ]
        , test "above a bar the money is whole" <|
            \_ -> [ Fmt.moneyShort "R$" 480.16, Fmt.moneyShort "R$" 21.95, Fmt.moneyShort "R$" 12345.5, Fmt.moneyShort "R$" 0, Fmt.moneyShort "R$" -0.2 ] |> Expect.equal [ "R$ 480", "R$ 22", "R$ 12.346", "R$ 0", "R$ 0" ]
        , test "bars carry their value only when few and wide enough for it" <|
            \_ ->
                [ Fmt.labelsFit 1280 12, Fmt.labelsFit 1280 13, Fmt.labelsFit 1280 14, Fmt.labelsFit 1280 30, Fmt.labelsFit 393 7, Fmt.labelsFit 393 8, Fmt.labelsFit 393 12, Fmt.labelsFit 393 2, Fmt.labelsFit 1280 0, Fmt.labelsFit 3000 13 ]
                    |> Expect.equal [ True, True, False, False, True, False, False, True, False, True ]
        , test "ids of the chart switches" <|
            \_ -> ( List.map Fmt.groupId [ ByDay, ByMonth ], List.map Fmt.unitId [ Money, Percent ] ) |> Expect.equal ( [ "day", "month" ], [ "money", "pct" ] )
        , test "range ids are the ones in test ids and translations" <|
            \_ -> List.map Fmt.rangeId Fmt.rangeKeys |> Expect.equal [ "7d", "30d", "90d", "12m", "all", "custom" ]
        ]
