module EnergyForecastTests exposing (suite)

import Expect
import Json.Decode as D
import Pages.EnergyFlow.Forecast as Forecast exposing (RateEta(..))
import Test exposing (Test, describe, test)


summary : Result D.Error Forecast.Summary
summary =
    D.decodeString Forecast.decoder """{"setup":{"bankDeviceId":"uni"},"model":{"kind":"default","solarGain":0.9,"loadGain":1.05,"idleW":60,"dayHours":1.2,"nightHours":0,
      "taper":[{"socPct":95,"maxW":3000},{"socPct":97,"maxW":1800},{"socPct":99,"maxW":600},{"socPct":100,"maxW":0}],"taperKind":"default"},
      "accuracy":{"horizons":[{"h":3,"n":4,"meanAbsErr":2.4,"bias":null}],"full":{"n":0,"meanAbsErrH":null,"biasH":null,"wrongCalls":0},"cutoff":null,"logged":2}}"""


suite : Test
suite =
    case summary of
        Err e ->
            test "decodes" (\_ -> Expect.fail (D.errorToString e))

        Ok s ->
            describe "Energy forecast"
                [ test "decodes the summary" (\_ -> Expect.equal ( s.bankDeviceId, List.map Tuple.first s.horizons, s.logged ) ( Just "uni", [ 3 ], 2 ))
                , test "at this rate: 49 % to full at 1.96 kW is 7–8 h, slowed near full" <|
                    \_ ->
                        case Forecast.rateEta s.model 24000 49 10 1960 of
                            Charging _ (Just ms) True ->
                                Expect.all [ Expect.greaterThan (7 * 3600000), Expect.lessThan (8.5 * 3600000) ] ms

                            other ->
                                Expect.fail (Debug.toString other)
                , test "at this rate: to the cut-off" <|
                    \_ -> Expect.equal (Forecast.rateEta s.model 24000 49 10 -2000) (Discharging -2000 (9360 / 2000 * 3600000))
                , test "the flow caps charging near full and drops the load at the cut-off" <|
                    \_ -> Expect.equal [ Forecast.batteryW s.model 50 True 2000 500, Forecast.batteryW s.model 98 True 5000 0, Forecast.batteryW s.model 10 False 1000 900 ] [ 1800 - 525 - 60, 1200, 900 ]
                ]
