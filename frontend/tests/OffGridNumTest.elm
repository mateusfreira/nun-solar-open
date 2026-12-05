module OffGridNumTest exposing (suite)

import Expect
import Pages.OffGrid.Num as Num exposing (Kind(..))
import Test exposing (Test, describe, test)


cases : Kind -> List ( String, Maybe Float ) -> List Test
cases kind =
    List.map (\( s, want ) -> test ("\"" ++ s ++ "\"") (\_ -> Num.parse kind s |> Expect.equal want))


suite : Test
suite =
    describe "Pages.OffGrid.Num.parse"
        [ describe "Amount (money, kWh, watts)"
            (cases Amount
                [ ( "13.872", Just 13872 )
                , ( "13,872", Just 13872 )
                , ( "13.872,50", Just 13872.5 )
                , ( "13,872.50", Just 13872.5 )
                , ( "R$ 13.872,50", Just 13872.5 )
                , ( "R$13872", Just 13872 )
                , ( "1.234.567", Just 1234567 )
                , ( "1.234.567,89", Just 1234567.89 )
                , ( "30000", Just 30000 )
                , ( "255,40", Just 255.4 )
                , ( "255.4", Just 255.4 )
                , ( "2,6", Just 2.6 )
                , ( "1.5", Just 1.5 )
                , ( "0.872", Just 0.872 )
                , ( ",5", Just 0.5 )
                , ( "  690 ", Just 690 )
                , ( "350 kWh", Just 350 )
                , ( "", Nothing )
                , ( "abc", Nothing )
                , ( "1.23,5", Nothing )
                , ( "1.2.3", Nothing )
                , ( "1,2,3.4", Nothing )
                ]
            )
        , describe "Fine (tariffs, battery kWh, m²): one separator is the decimal"
            (cases Fine
                [ ( "1.035", Just 1.035 )
                , ( "0,95345", Just 0.95345 )
                , ( "4,8", Just 4.8 )
                , ( "2.6", Just 2.6 )
                , ( "1.234,5", Just 1234.5 )
                ]
            )
        ]
