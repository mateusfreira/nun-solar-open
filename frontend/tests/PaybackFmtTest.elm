module PaybackFmtTest exposing (suite)

import Expect
import I18n exposing (Locale(..))
import Pages.Payback.Fmt as Fmt exposing (RangeKey(..))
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
        , test "range ids are the ones in test ids and translations" <|
            \_ -> List.map Fmt.rangeId Fmt.rangeKeys |> Expect.equal [ "7d", "30d", "90d", "12m", "all", "custom" ]
        ]
