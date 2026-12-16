module Pages.OffGrid exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Off-grid Start: from electricity bills to a shopping list, as a game in six
levels. Your bills → your house's big loads → your sun → panels → batteries →
budget and journey. The house on the left fills up as you play; the meter shows
how off-grid you would be. Saved on the server as you go.
-}

import Api
import Dict exposing (Dict)
import File exposing (File)
import File.Select
import Html exposing (Html, a, button, div, h2, h3, h4, input, label, li, p, span, strong, text, ul)
import Html.Attributes as HA exposing (class, classList, disabled, href, placeholder, type_, value)
import Html.Events exposing (onBlur, onClick, onInput)
import Html.Keyed as Keyed
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.EnergyFlow.Scene as Scene
import Pages.OffGrid.Bars as Bars
import Pages.OffGrid.Catalog as Catalog
import Pages.OffGrid.Num as Num
import Pages.OffGrid.Sim as Sim
import Pages.PlannerTabs as PlannerTabs
import Ports
import Process
import Regex
import Shared exposing (Effect, Shared, testid)
import Svg exposing (g, rect, svg, text_)
import Svg.Attributes as A
import Task
import Time
import Url



-- MODEL


type Remote a
    = Idle
    | Loading
    | Failed String
    | Loaded a


type alias BillRow =
    { month : String, kwh : String, paid : String, fromBill : Bool }


type alias Place =
    { name : String, admin : String, country : String, lat : Float, lon : Float }


type alias ClimateMonth =
    { month : String, avgSun : Float, sunshineHours : Maybe Float, cloudyDays : Int, rainMm : Float, tempC : Maybe Float }


type alias Climate =
    { days : List Sim.Day
    , months : List ClimateMonth
    , streak : Maybe { days : Int, from : String, to : String }
    , unavailable : List String
    }


type alias BillRead =
    { months : List Sim.Bill
    , tariff : Maybe Float
    , gridMinKwh : Maybe Float
    , utility : Maybe String
    , warnings : List String
    }


type alias ApplianceRow =
    { kind : String, count : Int, watts : String }


type alias Model =
    { level : Int
    , dir : String -- "next" | "back" | "none": which way the last level change went (the card slides in from that side)
    , unlocked : Int
    , bills : List BillRow
    , form : Dict String String
    , gridMin : String -- "30" | "50" | "100" | "custom"
    , keepGrid : Bool
    , creditSurplus : Bool
    , acInverter : Bool
    , peakMeasured : Bool
    , appliances : List ApplianceRow
    , panels : Int
    , batteries : Int
    , cityQuery : String
    , geo : Remote (List Place)
    , place : Maybe Place
    , climate : Remote Climate
    , climateKey : String
    , billRead : Remote BillRead
    , billStage : ( String, Int ) -- in-browser reading: "start" | "pdf" | "ocr-load" | "ocr" | "server", percent
    , billFile : Maybe File -- the bill being read (sent to the server when the browser finds no months)
    , picker : Maybe { row : Int, year : Int }
    , queue : List File
    , currency : String
    , settingsPrice : Maybe Float
    , loaded : Bool
    , saveToken : Int
    , savedJson : String
    , journeyKey : String
    , combos : List Sim.Combo
    , invCombos : List Sim.Combo -- inverter + batteries with the automatic unit count (what "Use this" on the budget level buys), when the plan differs: a station or a unit count picked by hand
    , kitCombos : List Sim.Combo -- level 7 "start small": the 24 V kit
    , stationCombos : List ( Catalog.PowerStation, List Sim.Combo )
    , copied : Bool -- the shopping list was just copied
    , confirmReset : Bool -- "Start over" asks first
    , openTip : String -- the one-line hint opened by a tap ("" = none)
    , billsOpen : Bool -- the month table, behind a button
    }


type alias Catalog =
    { kind : String, icon : String, name : String, watts : Float, surge : Float, isAc : Bool }


catalog : List Catalog
catalog =
    [ { kind = "shower", icon = "🚿", name = "Electric shower", watts = 6500, surge = 1, isAc = False }
    , { kind = "ac9", icon = "❄️", name = "AC 9,000 BTU", watts = 900, surge = 3, isAc = True }
    , { kind = "ac12", icon = "❄️", name = "AC 12,000 BTU", watts = 1200, surge = 3, isAc = True }
    , { kind = "ac18", icon = "❄️", name = "AC 18,000 BTU", watts = 1800, surge = 3, isAc = True }
    , { kind = "ac24", icon = "❄️", name = "AC 24,000 BTU", watts = 2400, surge = 3, isAc = True }
    , { kind = "centralac", icon = "🏢", name = "Central AC", watts = 5000, surge = 3, isAc = True }
    , { kind = "airfryer", icon = "🍟", name = "Air fryer", watts = 1500, surge = 1, isAc = False }
    , { kind = "oven", icon = "🔥", name = "Electric oven", watts = 2500, surge = 1, isAc = False }
    , { kind = "cooktop", icon = "🍳", name = "Induction cooktop", watts = 3500, surge = 1, isAc = False }
    , { kind = "dishwasher", icon = "🍽️", name = "Dishwasher", watts = 1800, surge = 1, isAc = False }
    , { kind = "washer", icon = "🧺", name = "Washing machine", watts = 500, surge = 2, isAc = False }
    , { kind = "dryer", icon = "👕", name = "Clothes dryer", watts = 2500, surge = 1, isAc = False }
    , { kind = "microwave", icon = "⏲️", name = "Microwave", watts = 1400, surge = 1, isAc = False }
    , { kind = "waterheater", icon = "♨️", name = "Water heater / boiler", watts = 3000, surge = 1, isAc = False }
    , { kind = "pump", icon = "💧", name = "Water or pool pump", watts = 750, surge = 3, isAc = False }
    , { kind = "ev", icon = "🚗", name = "EV charger", watts = 7400, surge = 1, isAc = False }
    , { kind = "other", icon = "➕", name = "Something else big", watts = 2000, surge = 1, isAc = False }
    ]


{-| The small things that run for hours (some all day and night). Together
they are the house's base load; `hours` is how long each runs in a day on
average (a fridge's compressor about a third of the time).
-}
type alias Small =
    { kind : String, icon : String, name : String, watts : Float, hours : Float, alwaysOn : Bool }


smallCatalog : List Small
smallCatalog =
    [ { kind = "fridge", icon = "🧊", name = "Refrigerator", watts = 150, hours = 8, alwaysOn = True }
    , { kind = "freezer", icon = "❄️", name = "Freezer", watts = 200, hours = 9, alwaysOn = True }
    , { kind = "internet", icon = "📶", name = "Internet (modem + Wi-Fi)", watts = 20, hours = 24, alwaysOn = True }
    , { kind = "tv", icon = "📺", name = "TV", watts = 100, hours = 5, alwaysOn = False }
    , { kind = "computer", icon = "💻", name = "Computer", watts = 150, hours = 6, alwaysOn = False }
    , { kind = "lights", icon = "💡", name = "LED bulbs", watts = 9, hours = 6, alwaysOn = False }
    , { kind = "fan", icon = "🌀", name = "Fan", watts = 70, hours = 8, alwaysOn = False }
    , { kind = "cameras", icon = "📹", name = "Cameras / alarm", watts = 8, hours = 24, alwaysOn = True }
    ]


smallFor : String -> Maybe Small
smallFor kind =
    List.filter (\c -> c.kind == kind) smallCatalog |> List.head


{-| The small things picked: all of them on at once (W), a day's energy, and
what runs through the night (12 h of the always-on ones).
-}
smallLoad : Model -> { watts : Float, kwhDay : Float, nightKwh : Float, any : Bool }
smallLoad model =
    let
        rows =
            model.appliances
                |> List.filterMap
                    (\a ->
                        smallFor a.kind
                            |> Maybe.map (\c -> ( c, toFloat a.count, parseNum a.watts |> Maybe.withDefault c.watts ))
                    )
                |> List.filter (\( _, n, w ) -> n > 0 && w > 0)

        sumBy f =
            rows |> List.map f |> List.sum
    in
    { watts = sumBy (\( _, n, w ) -> n * w)
    , kwhDay = sumBy (\( c, n, w ) -> n * w * c.hours / 1000)
    , nightKwh = sumBy (\( c, n, w ) -> if c.alwaysOn then n * w * (c.hours / 24 * 12) / 1000 else 0)
    , any = not (List.isEmpty rows)
    }


catalogFor : String -> Maybe Catalog
catalogFor kind =
    List.filter (\c -> c.kind == kind) catalog |> List.head


defaults : Dict String String
defaults =
    Dict.fromList
        [ ( "tariff", "" )
        , ( "gridMinCustom", "" )
        , ( "baseLoad", "" )
        , ( "measuredPeak", "" )
        , ( "panelModel", "tsun-600" )
        , ( "panelW", "600" )
        , ( "panelPrice", "687.27" )
        , ( "panelArea", "2.58" )
        , ( "roofArea", "" )
        , ( "loss", "20" )
        , ( "batModel", "unipower-48-100" )
        , ( "batKwh", "4.8" )
        , ( "batUsable", "90" )
        , ( "batPrice", "5947" )
        , ( "batKw", "2.4" )
        , ( "dayShare", "40" )
        , ( "budget", "" )
        , ( "extras", "20" )
        , ( "invModel", "felicity-5048" )
        , ( "sysKind", "inverter" ) -- "inverter" (+ batteries, installer) | "station" (plug & play)
        , ( "stationModel", "" )
        , ( "inv0Kw", "3" )
        , ( "inv0Surge", "6" )
        , ( "inv0Price", "3500" )
        , ( "inv1Kw", "5" )
        , ( "inv1Surge", "10" )
        , ( "inv1Price", "5500" )
        , ( "inv2Kw", "8" )
        , ( "inv2Surge", "16" )
        , ( "inv2Price", "9000" )
        , ( "inv3Kw", "12" )
        , ( "inv3Surge", "24" )
        , ( "inv3Price", "14000" )
        ]


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { level = 1
      , dir = "none"
      , unlocked = 1
      , bills = []
      , form = defaults
      , gridMin = "50"
      , keepGrid = True
      , creditSurplus = False
      , acInverter = True
      , peakMeasured = False
      , appliances = List.map (\c -> { kind = c.kind, count = 0, watts = String.fromFloat c.watts }) catalog ++ List.map (\c -> { kind = c.kind, count = 0, watts = String.fromFloat c.watts }) smallCatalog
      , panels = 0
      , batteries = 0
      , cityQuery = ""
      , geo = Idle
      , place = Nothing
      , climate = Idle
      , climateKey = ""
      , billRead = Idle
      , billStage = ( "start", 0 )
      , billFile = Nothing
      , picker = Nothing
      , queue = []
      , currency = "R$"
      , settingsPrice = Nothing
      , loaded = False
      , saveToken = 0
      , savedJson = ""
      , journeyKey = ""
      , invCombos = []
      , combos = []
      , kitCombos = []
      , copied = False
      , confirmReset = False
      , openTip = ""
      , billsOpen = False
      , stationCombos = []
      }
    , Cmd.batch
        [ Api.getJson "/api/planner/offgrid" (D.field "plan" D.value) PlanLoaded
        , Api.getJson "/api/settings" settingsDecoder SettingsLoaded
        ]
    )


settingsDecoder : D.Decoder ( String, Maybe Float )
settingsDecoder =
    D.map2 Tuple.pair
        (D.oneOf [ D.field "currency" D.string |> D.map (\c -> if String.isEmpty (String.trim c) then "R$" else c), D.succeed "R$" ])
        (D.oneOf [ D.field "electricity_price" D.string |> D.map String.toFloat, D.succeed Nothing ])


onEvent : Shared.Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Ports.fromJs FromJs



-- NUMBERS FROM THE FORM


raw : String -> Model -> String
raw key model =
    Dict.get key model.form |> Maybe.withDefault ""


{-| How a field is read: money, kWh and watts take "13.872" as thirteen thousand (Brazil);
tariffs, battery kWh, kW and m² take a single separator as the decimal.
-}
kindOf : String -> Num.Kind
kindOf key =
    if List.member key [ "tariff", "panelArea", "batKwh", "batKw", "inv0Kw", "inv0Surge" ] then
        Num.Fine

    else
        Num.Amount


{-| Fields that hold money: they show the currency inside the box.
-}
isMoneyKey : String -> Bool
isMoneyKey key =
    List.member key [ "panelPrice", "batPrice", "inv0Price", "budget", "tariff" ]


num : String -> Model -> Float
num key model =
    case Num.parse (kindOf key) (raw key model) of
        Just v ->
            v

        Nothing ->
            Dict.get key defaults |> Maybe.andThen String.toFloat |> Maybe.withDefault 0


numMaybe : String -> Model -> Maybe Float
numMaybe key model =
    Num.parse (kindOf key) (raw key model) |> Maybe.andThen (\v -> if v > 0 then Just v else Nothing)


parseNum : String -> Maybe Float
parseNum s =
    Num.parse Num.Amount s


{-| The number written back the way this language writes it ("13872" -> "13.872" in Portuguese),
so people see what was understood. Left as typed when that would lose digits.
-}
tidyNum : Shared -> Num.Kind -> String -> String
tidyNum shared kind s =
    case ( kind, Num.parse kind s ) of
        ( Num.Amount, Just v ) ->
            case List.filter (\d -> abs (toFloat (round (v * toFloat (10 ^ d))) / toFloat (10 ^ d) - v) < 1.0e-9) [ 0, 2 ] of
                d :: _ ->
                    fmtNum shared d v

                [] ->
                    s

        _ ->
            s


validBills : Model -> List Sim.Bill
validBills model =
    model.bills
        |> List.filterMap
            (\b ->
                case parseNum b.kwh of
                    Just k ->
                        if String.length b.month == 7 && k >= 0 then
                            Just { month = b.month, kwh = k, paid = parseNum b.paid |> Maybe.andThen (\p -> if p > 0 then Just p else Nothing) }

                        else
                            Nothing

                    Nothing ->
                        Nothing
            )
        |> List.sortBy .month


tariffInfo : Model -> { value : Float, source : String }
tariffInfo model =
    case numMaybe "tariff" model of
        Just t ->
            { value = t, source = "typed" }

        Nothing ->
            case Sim.tariffFromBills (validBills model) of
                Just t ->
                    { value = t, source = "bills" }

                Nothing ->
                    case model.settingsPrice of
                        Just t ->
                            { value = t, source = "settings" }

                        Nothing ->
                            { value = 1, source = "default" }


gridMinKwh : Model -> Float
gridMinKwh model =
    if model.gridMin == "custom" then
        num "gridMinCustom" model

    else
        String.toFloat model.gridMin |> Maybe.withDefault 0


simConfig : Model -> Sim.Config
simConfig model =
    { lossPct = num "loss" model
    , dayShare = num "dayShare" model / 100
    , tariff = (tariffInfo model).value
    , gridMinKwh = gridMinKwh model
    , keepGrid = model.keepGrid
    , creditSurplus = model.creditSurplus
    , extrasPct = num "extras" model
    }


panelOf : Model -> Sim.Panel
panelOf model =
    { watts = num "panelW" model, price = num "panelPrice" model, areaM2 = num "panelArea" model }


batteryOf : Model -> Sim.Battery
batteryOf model =
    { kwh = num "batKwh" model, usablePct = num "batUsable" model, price = num "batPrice" model, maxDischargeKw = num "batKw" model }


{-| One unit of the inverter model picked on level 7.
-}
baseInverter : Model -> Maybe Sim.Inverter
baseInverter model =
    case Catalog.inverterById (raw "invModel" model) of
        Just im ->
            Just { name = im.name, kw = im.kw, surgeKw = im.surgeKw, price = im.price }

        Nothing ->
            if num "inv0Kw" model > 0 then
                Just { name = fmtKw (num "inv0Kw" model) ++ " kW", kw = num "inv0Kw" model, surgeKw = num "inv0Surge" model, price = num "inv0Price" model }

            else
                Nothing


{-| The power station picked on level 7, when the plan is one (battery,
inverter and solar charger in one box).
-}
stationOf : Model -> Maybe Catalog.PowerStation
stationOf model =
    if raw "sysKind" model == "station" then
        Catalog.stationById (raw "stationModel" model)

    else
        Nothing


{-| A power station as the plan's battery bank: its kWh, its price, and its AC
output as the power it delivers.
-}
stationBattery : Catalog.PowerStation -> Sim.Battery
stationBattery st =
    { kwh = st.kwh, usablePct = 90, price = st.price, maxDischargeKw = st.acW / 1000 }


{-| The station plus its extra packs: more kWh, more price, same output.
-}
stationBatteryWith : ( Maybe Catalog.StationPack, Int ) -> Catalog.PowerStation -> Sim.Battery
stationBatteryWith ( pack, n ) st =
    let
        b =
            stationBattery st
    in
    case pack of
        Just pk ->
            { b | kwh = st.kwh + toFloat n * pk.kwh, price = st.price + toFloat n * pk.price }

        Nothing ->
            b


{-| The extra pack picked for the station, and how many (only one that fits
this station, at most its `maxPacks`).
-}
stationPacksOf : Model -> Catalog.PowerStation -> ( Maybe Catalog.StationPack, Int )
stationPacksOf model st =
    case Catalog.packById (raw "stationPack" model) of
        Just pk ->
            if List.member st.id pk.fits then
                ( Just pk, clamp 0 pk.maxPacks (String.toInt (raw "stationPacks" model) |> Maybe.withDefault 0) )

            else
                ( Nothing, 0 )

        Nothing ->
            ( Nothing, 0 )


{-| How a catalog battery fits the picked inverter: `Just 1` as it is, `Just n`
with n in series (12 V batteries on a 48 V inverter: 4), `Nothing` when it
does not fit (a 48 V battery on a 24 V inverter). Any battery fits a custom
inverter: the person typed its numbers.
-}
batteryFit : Model -> Catalog.BatteryModel -> Maybe Int
batteryFit model bm =
    case Catalog.inverterById (raw "invModel" model) of
        Nothing ->
            Just 1

        Just im ->
            let
                n =
                    (Sim.batteryRule { needsBattery = True, inverterVolts = im.batteryVolts, batteryVolts = bm.volts }).step
            in
            if bm.volts > im.batteryVolts * 1.2 || abs (toFloat n * bm.volts - im.batteryVolts) > im.batteryVolts * 0.2 then
                Nothing

            else
                Just n


{-| What the smallest bank of this battery costs on the picked inverter: its
price, times the batteries that go in series (four 12 V ones on 48 V).
-}
bankPrice : Model -> Catalog.BatteryModel -> Float
bankPrice model bm =
    bm.price * toFloat (Maybe.withDefault 1 (batteryFit model bm))


{-| After a new inverter: keep the battery if it fits, or switch to the
best value of the inverter's own voltage (price per year of warranty).
-}
fitBattery : Model -> Model
fitBattery model =
    case Catalog.batteryById (raw "batModel" model) of
        Just bm ->
            if batteryFit model bm /= Nothing then
                model

            else
                case Catalog.batteries |> List.filter (\b -> batteryFit model b /= Nothing) |> batteriesByPreference model |> List.head of
                    Just b ->
                        withBattery b.id model

                    Nothing ->
                        model

        Nothing ->
            model


{-| Does an inverter's (or station's) AC output suit the house's outlets?
"127" (often called 110 V), "220", or "split" (127 V outlets and 220 V for
the shower or AC: an inverter with a 127/220 V split-phase output). Not
answered yet: everything fits.
-}
acFits : Model -> String -> Bool
acFits model ac =
    case raw "outlets" model of
        "127" ->
            String.contains "127" ac

        "220" ->
            String.contains "220" ac

        "split" ->
            String.contains "127/220" ac

        _ ->
            True


{-| Can this inverter run the house's outlets? A 127/220 V house (split phase)
also takes 127 V models that pair up in split phase (`splitMin` units or more).
-}
invFits : Model -> Catalog.InverterModel -> Bool
invFits model im =
    acFits model im.ac || pairsSplit model im


pairsSplit : Model -> Catalog.InverterModel -> Bool
pairsSplit model im =
    raw "outlets" model == "split" && im.splitMin >= 2 && not (String.contains "127/220" im.ac)


{-| The fewest inverters the plan can have: 1, or the pair (or more) a split
phase needs.
-}
minUnits : Model -> Int
minUnits model =
    case Catalog.inverterById (raw "invModel" model) of
        Just im ->
            if pairsSplit model im then
                im.splitMin

            else
                1

        Nothing ->
            1


outletsText : String -> String
outletsText o =
    case o of
        "split" ->
            "127/220 V"

        "" ->
            ""

        v ->
            v ++ " V"


{-| The 24 V kit, a cheap way in: the 24 V inverter for these outlets and the
24 V battery that, within 1.5 × the cheapest one, cost the least per year of
warranty (`Catalog.smallValue`).
-}
smallKitFor : Model -> Maybe ( Catalog.InverterModel, Catalog.BatteryModel )
smallKitFor model =
    Maybe.map2 Tuple.pair
        (Catalog.inverters |> List.filter (\i -> i.batteryVolts == 24 && acFits model i.ac) |> Catalog.smallValue)
        (Catalog.batteries |> List.filter (\b -> b.volts == 24) |> Catalog.smallValue)


{-| After the outlets change: keep the inverter if it suits them, or switch to
the best value that does (price per year of warranty; same battery voltage first).
-}
fitInverter : Model -> Model
fitInverter model =
    case Catalog.inverterById (raw "invModel" model) of
        Just im ->
            if invFits model im then
                model

            else
                let
                    ok =
                        List.filter (\i -> acFits model i.ac) Catalog.inverters |> List.sortBy (\i -> Catalog.rankKey i.price i.warrantyYears)

                    sameVolts =
                        List.filter (\i -> i.batteryVolts == im.batteryVolts) ok
                in
                case List.head (sameVolts ++ ok) of
                    Just i ->
                        setForm "invModel" i.id model |> fitBattery

                    Nothing ->
                        model

        Nothing ->
            model


stationCap : Model -> Catalog.PowerStation -> Int
stationCap model st =
    Sim.stationPanels st.solarW (num "panelW" model)


{-| No inverter to buy (it is inside the power station, or one is already there).
-}
noInverter : Sim.Inverter
noInverter =
    { name = "—", kw = 1.0e6, surgeKw = 1.0e6, price = 0 }


{-| One unit of a catalog inverter at its price, whatever the peak.
-}
oneUnit : Catalog.InverterModel -> Sim.Inverter
oneUnit im =
    { name = im.name, kw = 1.0e6, surgeKw = 1.0e6, price = im.price }


{-| What the plan simulates: with a power station, one station and only the
panels its solar input takes (a panel bigger than the input is clipped).
-}
planSetup : Model -> { panels : Int, batteries : Int }
planSetup model =
    case stationOf model of
        Just st ->
            { panels = min model.panels (stationCap model st), batteries = 1 }

        Nothing ->
            { panels = model.panels, batteries = model.batteries }


planPanel : Model -> Sim.Panel
planPanel model =
    case stationOf model of
        Just st ->
            Sim.stationPanel st.solarW (panelOf model)

        Nothing ->
            panelOf model


planBattery : Model -> Sim.Battery
planBattery model =
    case stationOf model of
        Just st ->
            stationBatteryWith (stationPacksOf model st) st

        Nothing ->
            batteryOf model


{-| The batteries the picked inverter needs: at least one string, in whole
strings (12 V batteries on a 48 V inverter: 4 at a time). A custom inverter
is assumed to need batteries too.
-}
batteryRuleOf : Model -> { min : Int, step : Int }
batteryRuleOf model =
    Sim.batteryRule
        { needsBattery = True
        , inverterVolts = Catalog.inverterById (raw "invModel" model) |> Maybe.map .batteryVolts |> Maybe.withDefault 0
        , batteryVolts = Catalog.batteryById (raw "batModel" model) |> Maybe.map .volts |> Maybe.withDefault 0
        }


{-| How many units the person chose with − / + on level 7 (Nothing: let the
plan decide).
-}
manualUnits : Model -> Maybe Int
manualUnits model =
    String.toInt (raw "invUnits" model) |> Maybe.map (clamp (minUnits model) maxInverterUnits)


{-| "I already have this inverter": it stays in the plan (a plan always has an
inverter), at no cost.
-}
invOwned : Model -> Bool
invOwned model =
    raw "invOwned" model == "1"


{-| A plan needs an inverter (or a power station): a catalog model, or one typed
with its power.
-}
hasInverter : Model -> Bool
hasInverter model =
    stationOf model /= Nothing || (baseInverter model |> Maybe.map (\i -> i.kw > 0) |> Maybe.withDefault False)


maxInverterUnits : Int
maxInverterUnits =
    12


{-| What the plan needs: enough units for the house peak, or (grid kept) for
the panels and batteries.
-}
suggestedUnits : Model -> Int
suggestedUnits model =
    case baseInverter model of
        Just i ->
            if model.keepGrid then
                unitsFor i (arrayWatts model / 1.25) 0

            else
                let
                    peak =
                        peakOf model
                in
                unitsFor i peak.watts peak.surgeWatts

        Nothing ->
            0


arrayWatts : Model -> Float
arrayWatts model =
    max (toFloat model.panels * num "panelW" model) (toFloat model.batteries * num "batKw" model * 1000) |> max 1000


{-| Units in the plan (and in the 3D house): the chosen count, or the suggestion
once there is something to connect.
-}
inverterUnits : Model -> Int
inverterUnits model =
    case ( stationOf model, manualUnits model ) of
        ( Just _, _ ) ->
            0

        ( Nothing, n_ ) ->
            inverterUnitsManual model n_


inverterUnitsManual : Model -> Maybe Int -> Int
inverterUnitsManual model manual =
    case manual of
        Just n ->
            n

        Nothing ->
            max (minUnits model) (suggestedUnits model)


{-| The inverters the plan can use. With a chosen count it is exactly that many
units (priced as such, whatever the peak; level 7 warns when they fall short),
otherwise one model the sizing multiplies as needed.
-}
inverters : Model -> List Sim.Inverter
inverters model =
    if stationOf model /= Nothing then
        [ noInverter ]

    else
        invertersFor model


invertersFor : Model -> List Sim.Inverter
invertersFor model =
    case ( manualUnits model, baseInverter model |> Maybe.map (ownedPrice model) ) of
        ( Just n, Just i ) ->
            [ { name =
                    if n == 1 then
                        i.name

                    else
                        String.fromInt n ++ " × " ++ i.name
              , kw = 1.0e6
              , surgeKw = 1.0e6
              , price = toFloat n * i.price
              }
            ]

        ( _, Just i ) ->
            let
                least =
                    minUnits model
            in
            if least > 1 then
                -- a split phase: the pair is the smallest unit the plan can buy
                [ { name = String.fromInt least ++ " × " ++ i.name, kw = i.kw * toFloat least, surgeKw = i.surgeKw * toFloat least, price = i.price * toFloat least } ]

            else
                [ i ]

        ( _, Nothing ) ->
            []


invLabel : Shared -> Model -> String -> String
invLabel shared model name =
    if invOwned model then
        name ++ " (" ++ tr shared "offgrid.inverter.ownedTag" "you have it" ++ ")"

    else
        name


ownedPrice : Model -> Sim.Inverter -> Sim.Inverter
ownedPrice model i =
    if invOwned model then
        { i | price = 0 }

    else
        i


fmtKw : Float -> String
fmtKw v =
    String.fromFloat (toFloat (round (v * 10)) / 10)


{-| How many units of an inverter carry `watts` with 25 % to spare and start a
`surge`; at least one.
-}
unitsFor : Sim.Inverter -> Float -> Float -> Int
unitsFor inv watts surge =
    if inv.kw <= 0 then
        0

    else
        max 1 (max (ceiling (watts * 1.25 / (inv.kw * 1000) - 1.0e-9)) (if inv.surgeKw > 0 then ceiling (surge / (inv.surgeKw * 1000) - 1.0e-9) else 1))


weatherDays : Model -> List Sim.Day
weatherDays model =
    case model.climate of
        Loaded c ->
            c.days

        _ ->
            []


avgDailyKwh : List Sim.Bill -> Float
avgDailyKwh bills =
    let
        days =
            List.map (.month >> Sim.daysInMonth) bills |> List.sum
    in
    if days == 0 then
        0

    else
        (List.map .kwh bills |> List.sum) / toFloat days


{-| The small things (lights, fridge, TV…) as one base load: twice the average power.
-}
baseLoadW : Model -> Float
baseLoadW model =
    case numMaybe "baseLoad" model of
        Just w ->
            w

        Nothing ->
            let
                avgW =
                    avgDailyKwh (validBills model) / 24 * 1000

                fromBills =
                    if avgW <= 0 then
                        500

                    else
                        toFloat (round (avgW * 2 / 50)) * 50
            in
            -- the small things picked on level 2, when they add up to more
            max fromBills (smallLoad model).watts


simAppliances : Model -> List Sim.Appliance
simAppliances model =
    model.appliances
        |> List.filterMap
            (\a ->
                catalogFor a.kind
                    |> Maybe.map
                        (\c ->
                            { kind = a.kind
                            , count = a.count
                            , watts = parseNum a.watts |> Maybe.withDefault c.watts
                            , surgeFactor =
                                if c.isAc && model.acInverter then
                                    1.2

                                else
                                    c.surge
                            , isAc = c.isAc
                            }
                        )
            )


peakOf : Model -> Sim.Peak
peakOf model =
    Sim.estimatePeak (baseLoadW model)
        (simAppliances model)
        (if model.peakMeasured then
            numMaybe "measuredPeak" model

         else
            Nothing
        )


{-| What the plan on the house costs, installation and extras included.
-}
planCost : Model -> Float
planCost model =
    let
        setup =
            planSetup model

    in
    Sim.cost (simConfig model) (planPanel model) (planBattery model) (planInverter model) setup


planInverter : Model -> Maybe Sim.Inverter
planInverter model =
    if model.keepGrid then
        Sim.arrayInverter (planPanel model) (planBattery model) (planSetup model) (inverters model)

    else
        Sim.pickInverter (peakOf model) (inverters model)


current : Model -> Sim.Result
current model =
    Sim.simulate (simConfig model) (planPanel model) (planBattery model) (validBills model) (weatherDays model) (planSetup model)



-- SAVED PLAN


encodePlan : Model -> E.Value
encodePlan model =
    E.object
        [ ( "level", E.int model.level )
        , ( "unlocked", E.int model.unlocked )
        , ( "levels", E.int 9 )
        , ( "bills", E.list (\b -> E.object [ ( "month", E.string b.month ), ( "kwh", E.string b.kwh ), ( "paid", E.string b.paid ), ( "fromBill", E.bool b.fromBill ) ]) model.bills )
        , ( "form", E.dict identity E.string model.form )
        , ( "gridMin", E.string model.gridMin )
        , ( "keepGrid", E.bool model.keepGrid )
        , ( "creditSurplus", E.bool model.creditSurplus )
        , ( "acInverter", E.bool model.acInverter )
        , ( "peakMeasured", E.bool model.peakMeasured )
        , ( "appliances", E.list (\a -> E.object [ ( "kind", E.string a.kind ), ( "count", E.int a.count ), ( "watts", E.string a.watts ) ]) (List.filter (\a -> a.count > 0 || Just a.watts /= Maybe.map (.watts >> String.fromFloat) (catalogFor a.kind)) model.appliances) )
        , ( "panels", E.int model.panels )
        , ( "batteries", E.int model.batteries )
        , ( "place"
          , case model.place of
                Just pl ->
                    E.object [ ( "name", E.string pl.name ), ( "admin", E.string pl.admin ), ( "country", E.string pl.country ), ( "lat", E.float pl.lat ), ( "lon", E.float pl.lon ) ]

                Nothing ->
                    E.null
          )
        ]


placeDecoder : D.Decoder Place
placeDecoder =
    D.map5 Place
        (D.field "name" D.string)
        (D.oneOf [ D.field "admin" D.string, D.succeed "" ])
        (D.oneOf [ D.field "country" D.string, D.succeed "" ])
        (D.field "lat" D.float)
        (D.field "lon" D.float)


applyPlan : D.Value -> Model -> Model
applyPlan v model =
    let
        get name dec fallback =
            D.decodeValue (D.field name dec) v |> Result.withDefault fallback

        -- plans saved before the outlets level (3) was added: 3+ move up one
        oldLevel n =
            if get "levels" D.int 8 < 9 && n >= 3 then
                n + 1

            else
                n

        billDec =
            D.map4 BillRow
                (D.field "month" D.string)
                (D.oneOf [ D.field "kwh" D.string, D.field "kwh" D.float |> D.map String.fromFloat ])
                (D.oneOf [ D.field "paid" D.string, D.succeed "" ])
                (D.oneOf [ D.field "fromBill" D.bool, D.succeed False ])

        savedApps =
            get "appliances" (D.list (D.map3 ApplianceRow (D.field "kind" D.string) (D.field "count" D.int) (D.field "watts" D.string))) []

        apps =
            model.appliances
                |> List.map
                    (\a ->
                        case List.filter (\s -> s.kind == a.kind) savedApps |> List.head of
                            Just s ->
                                { a | count = max 0 s.count, watts = s.watts }

                            Nothing ->
                                a
                    )
    in
    { model
        | level = clamp 1 9 (oldLevel (get "level" D.int 1))
        , unlocked = clamp 1 9 (oldLevel (get "unlocked" D.int 1))
        , bills = get "bills" (D.list billDec) []
        , form =
            let
                saved =
                    get "form" (D.dict D.string) Dict.empty

                -- plans from before the pick lists: keep their own numbers
                legacy key numKey m =
                    if Dict.member numKey saved && not (Dict.member key saved) then
                        Dict.insert key "custom" m

                    else
                        m
            in
            Dict.union saved defaults
                |> legacy "panelModel" "panelW"
                |> legacy "batModel" "batKwh"
                -- 0 inverters used to mean "I already have one": now it is a box to tick
                |> (\f ->
                        if Dict.get "invUnits" f == Just "0" then
                            f |> Dict.remove "invUnits" |> Dict.insert "invOwned" "1"

                        else
                            f
                   )
        , gridMin = get "gridMin" D.string model.gridMin
        , keepGrid = get "keepGrid" D.bool True
        , creditSurplus = get "creditSurplus" D.bool False
        , acInverter = get "acInverter" D.bool True
        , peakMeasured = get "peakMeasured" D.bool False
        , appliances = apps
        , panels = max 0 (get "panels" D.int 0)
        , batteries = max 0 (get "batteries" D.int 0)
        , place = get "place" (D.nullable placeDecoder) Nothing
        , cityQuery = get "place" (D.nullable (D.field "name" D.string)) Nothing |> Maybe.withDefault ""
    }



-- UPDATE


type Msg
    = PlanLoaded (Result Http.Error D.Value)
    | SettingsLoaded (Result Http.Error ( String, Maybe Float ))
    | GoLevel Int
    | Next
    | Back
    | SetField String String
    | PickPanel String
    | PickBattery String
    | PickInverter String
    | InverterUnits Int
    | InverterAuto
    | AddBill
    | RemoveBill Int
    | BillMonth Int String
    | OpenPicker Int
    | PickerYear Int
    | ClosePicker
    | AddLast12
    | OpenBills Bool
    | BillKwh Int String
    | BillPaid Int String
    | PickBills
    | GotBills File (List File)
    | BillWasRead (Result Http.Error BillRead)
    | BillAsUrl File String
    | FromJs D.Value
    | BillFromServer (Result Http.Error BillRead)
    | SetGridMin String
    | SetKeepGrid Bool
    | SetCredit Bool
    | ApplianceCount String Int
    | ApplianceWatts String String
    | SetAcInverter Bool
    | SetPeakMeasured Bool
    | CityQuery String
    | SearchCity
    | GeoLoaded (Result Http.Error (List Place))
    | PickPlace Place
    | ClimateLoaded String (Result Http.Error Climate)
    | Panels Int
    | Batteries Int
    | PickPack String
    | Packs Int
    | Setup Int Int
    | SetSysKind String
    | PickStation String
    | UseKit String String Int Int
    | UsePlan Int Int
    | SetOutlets String
    | UseStation String Int
    | Save Int
    | Saved (Result Http.Error ())
    | AskReset Bool
    | SetInvOwned Bool
    | TidyField String
    | TidyBill Int
    | ToggleTip String
    | Reset
    | CopyList String
    | PrintList
    | CopiedDone


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    let
        ( m, cmd, fx ) =
            step shared msg model
    in
    finish shared model m cmd fx


finish : Shared -> Model -> Model -> Cmd Msg -> List Effect -> ( Model, Cmd Msg, List Effect )
finish shared old m cmd fx =
    let
        json =
            E.encode 0 (encodePlan m)

        ( m1, saveCmd ) =
            if m.loaded && json /= m.savedJson then
                ( { m | saveToken = m.saveToken + 1, savedJson = json }, Process.sleep 700 |> Task.perform (\_ -> Save (m.saveToken + 1)) )

            else
                ( m, Cmd.none )

        ( m2, climateCmd ) =
            ensureClimate shared m1

        -- a new level: bring its top into view (smoothly) when the person
        -- clicked Next / Back at the bottom of a long level
        scrollCmd =
            if old.loaded && m.level /= old.level then
                Ports.js (E.object [ ( "kind", E.string "offgrid.levelChanged" ) ])

            else
                Cmd.none
    in
    ( ensureJourney m2, Cmd.batch [ cmd, saveCmd, climateCmd, scrollCmd ], fx )


billRange : Model -> Maybe ( String, String )
billRange model =
    case validBills model of
        [] ->
            Nothing

        (first :: _) as bs ->
            Just ( first.month, List.reverse bs |> List.head |> Maybe.map .month |> Maybe.withDefault first.month )


ensureClimate : Shared -> Model -> ( Model, Cmd Msg )
ensureClimate _ model =
    case ( model.place, billRange model ) of
        ( Just pl, Just ( from, to ) ) ->
            let
                key =
                    String.join "," [ String.fromFloat pl.lat, String.fromFloat pl.lon, from, to ]
            in
            if key == model.climateKey then
                ( model, Cmd.none )

            else
                ( { model | climateKey = key, climate = Loading }
                , Api.getJson
                    ("/api/planner/climate?lat=" ++ String.fromFloat pl.lat ++ "&lon=" ++ String.fromFloat pl.lon ++ "&from=" ++ from ++ "&to=" ++ to)
                    climateDecoder
                    (ClimateLoaded key)
                )

        _ ->
            ( model, Cmd.none )


{-| The journey (every panel × battery count) is worked out on the last level only,
and again only when something it depends on changed.
-}
ensureJourney : Model -> Model
ensureJourney model =
    if model.level /= 5 && model.level /= 9 then
        model

    else
        let
            bills =
                validBills model

            peak =
                peakOf model

            key =
                E.encode 0
                    (E.list identity
                        [ E.dict identity E.string model.form
                        , E.string model.climateKey
                        , E.string model.gridMin
                        , E.list E.bool [ model.keepGrid, model.creditSurplus, model.acInverter, model.peakMeasured ]
                        , E.list (\b -> E.list E.string [ b.month, b.kwh, b.paid ]) model.bills
                        , E.list (\a -> E.list E.string [ a.kind, String.fromInt a.count, a.watts ]) model.appliances
                        , E.string (Maybe.withDefault "" (Maybe.map (\c -> String.fromInt (List.length c.days)) (loadedClimate model)))
                        ]
                    )
        in
        if key == model.journeyKey then
            model

        else
            let
                cfg =
                    simConfig model

                sizes =
                    Sim.batteriesFor cfg (batteryOf model) bills

                cover =
                    Sim.panelsToCover cfg (panelOf model) bills (weatherDays model)

                rule =
                    batteryRuleOf model

                -- at least one panel, and (every catalog inverter runs from a
                -- battery bank) at least one string of batteries
                limFor m =
                    case stationOf m of
                        Just st ->
                            { maxPanels = stationCap m st, maxBatteries = 1, minPanels = 1, minBatteries = 1, batteryStep = 1 }

                        Nothing ->
                            { maxPanels = clamp 4 40 (cover * 2 + 2), maxBatteries = max rule.min (clamp 2 20 (sizes.days3 + 2)), minPanels = 1, minBatteries = rule.min, batteryStep = rule.step }

                panel =
                    panelOf model

                weather =
                    weatherDays model
            in
            { model
                | journeyKey = key
                , combos = Sim.combos cfg (planPanel model) (planBattery model) (inverters model) peak bills weather (limFor model)
                , invCombos =
                    if budgetUsesPlan model then
                        []

                    else
                        let
                            m =
                                model |> setForm "sysKind" "inverter" |> setForm "invUnits" ""
                        in
                        Sim.combos cfg (planPanel m) (planBattery m) (inverters m) peak bills weather (limFor m)
                , kitCombos =
                    case smallKitFor model of
                        Just ( im, bm ) ->
                            Sim.combos cfg
                                panel
                                { kwh = bm.kwh, usablePct = bm.usablePct, price = bm.price, maxDischargeKw = bm.maxKw }
                                [ oneUnit im ]
                                peak
                                bills
                                weather
                                { maxPanels = max 1 (floor (im.kw * 1000 / max 1 panel.watts)), maxBatteries = 4, minPanels = 1, minBatteries = 1, batteryStep = 1 }

                        Nothing ->
                            []
                , stationCombos =
                    Catalog.powerStations
                        |> List.filter (\st -> acFits model st.ac)
                        |> List.map
                            (\st ->
                                ( st
                                , Sim.combos cfg
                                    (Sim.stationPanel st.solarW panel)
                                    (stationBattery st)
                                    [ noInverter ]
                                    peak
                                    bills
                                    weather
                                    { maxPanels = Sim.stationPanels st.solarW panel.watts, maxBatteries = 1, minPanels = 1, minBatteries = 1, batteryStep = 1 }
                                )
                            )
            }


loadedClimate : Model -> Maybe Climate
loadedClimate model =
    case model.climate of
        Loaded c ->
            Just c

        _ ->
            Nothing


setForm : String -> String -> Model -> Model
setForm k v model =
    { model | form = Dict.insert k v model.form }


withBattery : String -> Model -> Model
withBattery id model =
    case Catalog.batteryById id of
        Just bm ->
            model
                |> setForm "batModel" id
                |> setForm "batKwh" (String.fromFloat bm.kwh)
                |> setForm "batUsable" (String.fromFloat bm.usablePct)
                |> setForm "batPrice" (String.fromFloat bm.price)
                |> setForm "batKw" (String.fromFloat bm.maxKw)

        Nothing ->
            setForm "batModel" "custom" model


updateBill : Int -> (BillRow -> BillRow) -> Model -> Model
updateBill idx fn model =
    { model | bills = List.indexedMap (\i b -> if i == idx then fn { b | fromBill = False } else b) model.bills }


nextMonth : String -> String
nextMonth m =
    case String.split "-" m |> List.map String.toInt of
        [ Just y, Just mo ] ->
            if mo >= 12 then
                String.fromInt (y + 1) ++ "-01"

            else
                String.fromInt y ++ "-" ++ String.padLeft 2 '0' (String.fromInt (mo + 1))

        _ ->
            ""


{-| The current month and year in the house's zone.
-}
today : Shared -> ( Int, Int )
today shared =
    let
        t =
            Time.millisToPosix shared.now
    in
    ( Time.toYear shared.zone t
    , case Time.toMonth shared.zone t of
        Time.Jan ->
            1

        Time.Feb ->
            2

        Time.Mar ->
            3

        Time.Apr ->
            4

        Time.May ->
            5

        Time.Jun ->
            6

        Time.Jul ->
            7

        Time.Aug ->
            8

        Time.Sep ->
            9

        Time.Oct ->
            10

        Time.Nov ->
            11

        Time.Dec ->
            12
    )


monthKey : Int -> Int -> String
monthKey y m =
    String.fromInt y ++ "-" ++ String.padLeft 2 '0' (String.fromInt m)


monthsAgo : Shared -> Int -> String
monthsAgo shared n =
    let
        ( y, m ) =
            today shared

        total =
            y * 12 + (m - 1) - n
    in
    monthKey (total // 12) (modBy 12 total + 1)


splitMonth : String -> ( Maybe Int, Maybe Int )
splitMonth month =
    case String.split "-" month |> List.map String.toInt of
        [ y, m ] ->
            ( y, m )

        _ ->
            ( Nothing, Nothing )


{-| From the budget level, a picked plan goes on to the panels, to customize.
-}
onToCustomize : Model -> Model
onToCustomize model =
    if model.level == 5 then
        goTo 6 model

    else
        model


canLeave : Model -> Int -> Bool
canLeave model level =
    case level of
        1 ->
            not (List.isEmpty (validBills model))

        3 ->
            List.member (raw "outlets" model) [ "127", "220", "split" ]

        7 ->
            hasInverter model

        _ ->
            True


goTo : Int -> Model -> Model
goTo target model =
    let
        lv =
            clamp 1 9 target
    in
    { model
        | level = lv
        , unlocked = max model.unlocked lv
        , dir =
            if lv > model.level then
                "next"

            else if lv < model.level then
                "back"

            else
                model.dir
    }


step : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
step shared msg model =
    case msg of
        PlanLoaded (Ok v) ->
            let
                m =
                    applyPlan v model |> fitInverter
            in
            ( { m | loaded = True, savedJson = E.encode 0 (encodePlan m) }, Cmd.none, [] )

        PlanLoaded (Err _) ->
            ( { model | loaded = True, savedJson = E.encode 0 (encodePlan model) }, Cmd.none, [] )

        SettingsLoaded (Ok ( cur, price )) ->
            ( { model | currency = cur, settingsPrice = price }, Cmd.none, [] )

        SettingsLoaded (Err _) ->
            ( model, Cmd.none, [] )

        GoLevel lv ->
            if lv <= model.unlocked then
                ( goTo lv model, Cmd.none, [] )

            else
                ( model, Cmd.none, [] )

        Next ->
            if canLeave model model.level then
                ( goTo (model.level + 1) model, Cmd.none, [] )

            else
                ( model, Cmd.none, [] )

        Back ->
            ( goTo (model.level - 1) model, Cmd.none, [] )

        SetField k v ->
            ( setForm k v model, Cmd.none, [] )

        TidyField k ->
            let
                tidy =
                    tidyNum shared (kindOf k) (raw k model)
            in
            if tidy == raw k model then
                ( model, Cmd.none, [] )

            else
                ( setForm k tidy model, Cmd.none, [] )

        TidyBill idx ->
            ( updateBill idx (\b -> { b | kwh = tidyNum shared Num.Amount b.kwh, paid = tidyNum shared Num.Amount b.paid }) model, Cmd.none, [] )

        PickPanel id ->
            case Catalog.panelById id of
                Just pm ->
                    ( model
                        |> setForm "panelModel" id
                        |> setForm "panelW" (String.fromFloat pm.watts)
                        |> setForm "panelPrice" (String.fromFloat pm.price)
                        |> setForm "panelArea" (String.fromFloat pm.areaM2)
                    , Cmd.none
                    , []
                    )

                Nothing ->
                    ( setForm "panelModel" "custom" model, Cmd.none, [] )

        InverterUnits n ->
            ( setForm "invUnits" (String.fromInt (clamp (minUnits model) maxInverterUnits n)) model, Cmd.none, [] )

        SetInvOwned owned ->
            ( setForm "invOwned"
                (if owned then
                    "1"

                 else
                    ""
                )
                model
            , Cmd.none
            , []
            )

        InverterAuto ->
            ( setForm "invUnits" "" model, Cmd.none, [] )

        PickInverter id ->
            if Catalog.inverterById id |> Maybe.map (\im -> not (invFits model im)) |> Maybe.withDefault False then
                ( model, Cmd.none, [] )

            else if Catalog.inverterById id /= Nothing then
                ( setForm "invModel" id model |> fitBattery, Cmd.none, [] )

            else
                ( setForm "invModel" "custom" model, Cmd.none, [] )

        PickBattery id ->
            case Catalog.batteryById id of
                Just bm ->
                    if batteryFit model bm == Nothing then
                        ( model, Cmd.none, [] )

                    else
                        ( withBattery id model, Cmd.none, [] )

                Nothing ->
                    ( withBattery id model, Cmd.none, [] )

        PickPack id ->
            ( model
                |> setForm "stationPack" id
                |> (\m -> if String.toInt (raw "stationPacks" m) == Nothing || raw "stationPacks" m == "0" then setForm "stationPacks" "1" m else m)
            , Cmd.none
            , []
            )

        Packs n ->
            ( setForm "stationPacks" (String.fromInt (max 0 n)) model, Cmd.none, [] )

        AddBill ->
            let
                last =
                    model.bills |> List.map .month |> List.filter (\mo -> String.length mo == 7) |> List.sort |> List.reverse |> List.head

                month =
                    case last of
                        Just l ->
                            nextMonth l

                        Nothing ->
                            monthsAgo shared 12
            in
            ( { model | bills = model.bills ++ [ { month = month, kwh = "", paid = "", fromBill = False } ] }, Cmd.none, [] )

        RemoveBill idx ->
            ( { model | bills = List.indexedMap Tuple.pair model.bills |> List.filter (\( i, _ ) -> i /= idx) |> List.map Tuple.second }, Cmd.none, [] )

        BillMonth idx v ->
            ( updateBill idx (\b -> { b | month = v }) { model | picker = Nothing }, Cmd.none, [] )

        OpenPicker idx ->
            let
                year =
                    List.drop idx model.bills |> List.head |> Maybe.andThen (.month >> splitMonth >> Tuple.first) |> Maybe.withDefault (Tuple.first (today shared))
            in
            if Maybe.map .row model.picker == Just idx then
                ( { model | picker = Nothing }, Cmd.none, [] )

            else
                ( { model | picker = Just { row = idx, year = year } }, Cmd.none, [] )

        PickerYear delta ->
            ( { model | picker = Maybe.map (\pk -> { pk | year = min (Tuple.first (today shared)) (pk.year + delta) }) model.picker }, Cmd.none, [] )

        ClosePicker ->
            ( { model | picker = Nothing }, Cmd.none, [] )

        OpenBills open ->
            ( { model | billsOpen = open }, Cmd.none, [] )

        AddLast12 ->
            let
                have =
                    List.map .month model.bills

                months =
                    List.range 1 12 |> List.reverse |> List.map (monthsAgo shared) |> List.filter (\mo -> not (List.member mo have))

                kept =
                    List.filter (\b -> not (String.isEmpty b.month && String.isEmpty b.kwh)) model.bills
            in
            ( { model | bills = kept ++ List.map (\mo -> { month = mo, kwh = "", paid = "", fromBill = False }) months |> List.sortBy .month }, Cmd.none, [] )

        BillKwh idx v ->
            ( updateBill idx (\b -> { b | kwh = v }) model, Cmd.none, [] )

        BillPaid idx v ->
            ( updateBill idx (\b -> { b | paid = v }) model, Cmd.none, [] )

        PickBills ->
            ( model, File.Select.files [ "image/png", "image/jpeg", "image/webp", "application/pdf" ] GotBills, [] )

        GotBills first rest ->
            readNext { model | queue = first :: rest }

        BillWasRead (Ok r) ->
            let
                merged =
                    List.foldl
                        (\b acc ->
                            let
                                row =
                                    { month = b.month, kwh = String.fromFloat b.kwh, paid = Maybe.map String.fromFloat b.paid |> Maybe.withDefault "", fromBill = True }
                            in
                            if List.any (\x -> x.month == b.month) acc then
                                List.map (\x -> if x.month == b.month then { row | paid = if row.paid == "" then x.paid else row.paid } else x) acc

                            else
                                acc ++ [ row ]
                        )
                        (List.filter (\b -> not (String.isEmpty b.month && String.isEmpty b.kwh)) model.bills)
                        r.months
                        |> List.sortBy .month

                withTariff m =
                    case ( r.tariff, numMaybe "tariff" m ) of
                        ( Just t, Nothing ) ->
                            if Sim.tariffFromBills (validBills m) == Nothing then
                                setForm "tariff" (String.fromFloat (toFloat (round (t * 100)) / 100)) m

                            else
                                m

                        _ ->
                            m

                withMin m =
                    case r.gridMinKwh of
                        Just g ->
                            if List.member g [ 30, 50, 100 ] then
                                { m | gridMin = String.fromFloat g }

                            else
                                m

                        Nothing ->
                            m

                ( next, cmd, fx ) =
                    readNext { model | bills = merged, billRead = Loaded r }
            in
            ( withMin (withTariff next), cmd, fx )

        BillWasRead (Err e) ->
            ( { model | billRead = Failed (Api.errorMessage e), queue = [] }, Cmd.none, [] )

        BillAsUrl file url ->
            ( model
            , Ports.js (E.object [ ( "kind", E.string "offgrid.readBill" ), ( "id", E.string (File.name file) ), ( "name", E.string (File.name file) ), ( "mime", E.string (File.mime file) ), ( "url", E.string url ) ])
            , []
            )

        FromJs v ->
            let
                jsField f dec =
                    D.decodeValue (D.field f dec) v
            in
            case ( jsField "kind" D.string, model.billFile ) of
                ( Ok "offgrid.billProgress", Just _ ) ->
                    ( { model | billStage = ( jsField "stage" D.string |> Result.withDefault "start", jsField "pct" D.int |> Result.withDefault 0 ) }, Cmd.none, [] )

                ( Ok "offgrid.billResult", Just file ) ->
                    case jsField "result" billReadDecoder of
                        Ok r ->
                            if List.isEmpty r.months then
                                billOnServer file model

                            else
                                step shared (BillWasRead (Ok r)) { model | billFile = Nothing }

                        Err _ ->
                            billOnServer file model

                _ ->
                    ( model, Cmd.none, [] )

        BillFromServer (Ok r) ->
            step shared (BillWasRead (Ok r)) { model | billFile = Nothing }

        BillFromServer (Err e) ->
            let
                why =
                    case e of
                        -- no AI model set up for bills: the browser was the only reader
                        Http.BadStatus 503 ->
                            tr shared "offgrid.bills.typeMonths" "Could not find the monthly history in this bill. Type the months below."

                        Http.BadBody m ->
                            if String.contains "Ollama" m then
                                tr shared "offgrid.bills.typeMonths" "Could not find the monthly history in this bill. Type the months below."

                            else
                                m

                        _ ->
                            tr shared "offgrid.bills.typeMonths" "Could not find the monthly history in this bill. Type the months below."
            in
            ( { model | billRead = Failed why, billFile = Nothing, queue = [] }, Cmd.none, [] )

        SetGridMin v ->
            ( { model | gridMin = v }, Cmd.none, [] )

        SetKeepGrid b ->
            ( { model | keepGrid = b }, Cmd.none, [] )

        SetCredit b ->
            ( { model | creditSurplus = b }, Cmd.none, [] )

        ApplianceCount kind n ->
            ( { model | appliances = List.map (\a -> if a.kind == kind then { a | count = clamp 0 20 n } else a) model.appliances }, Cmd.none, [] )

        ApplianceWatts kind w ->
            ( { model | appliances = List.map (\a -> if a.kind == kind then { a | watts = w } else a) model.appliances }, Cmd.none, [] )

        SetAcInverter b ->
            ( { model | acInverter = b }, Cmd.none, [] )

        SetPeakMeasured b ->
            ( { model | peakMeasured = b }, Cmd.none, [] )

        CityQuery q ->
            ( { model | cityQuery = q }, Cmd.none, [] )

        SearchCity ->
            if String.length (String.trim model.cityQuery) < 2 then
                ( model, Cmd.none, [] )

            else
                ( { model | geo = Loading }
                , Api.getJson ("/api/planner/geocode?q=" ++ Url.percentEncode (String.trim model.cityQuery) ++ "&lang=" ++ Shared.t shared "offgrid.lang") (D.list placeDecoder) GeoLoaded
                , []
                )

        GeoLoaded (Ok list) ->
            case list of
                [ only ] ->
                    ( { model | geo = Loaded list, place = Just only, cityQuery = only.name }, Cmd.none, [] )

                _ ->
                    ( { model | geo = Loaded list }, Cmd.none, [] )

        GeoLoaded (Err e) ->
            ( { model | geo = Failed (Api.errorMessage e) }, Cmd.none, [] )

        PickPlace pl ->
            ( { model | place = Just pl, cityQuery = pl.name, geo = Idle }, Cmd.none, [] )

        ClimateLoaded key res ->
            if key /= model.climateKey then
                ( model, Cmd.none, [] )

            else
                case res of
                    Ok c ->
                        ( { model | climate = Loaded c }, Cmd.none, [] )

                    Err e ->
                        ( { model | climate = Failed (Api.errorMessage e) }, Cmd.none, [] )

        Panels n ->
            ( { model | panels = clamp 0 200 n }, Cmd.none, [] )

        Batteries n ->
            ( { model | batteries = clamp 0 100 n }, Cmd.none, [] )

        Setup p b ->
            ( { model | panels = clamp 0 200 p, batteries = clamp 0 100 b }, Cmd.none, [] )

        SetSysKind k ->
            if k == "station" then
                ( model
                    |> setForm "sysKind" "station"
                    |> setForm "stationModel"
                        (if Catalog.stationById (raw "stationModel" model) /= Nothing then
                            raw "stationModel" model

                         else
                            Catalog.powerStations |> List.head |> Maybe.map .id |> Maybe.withDefault ""
                        )
                , Cmd.none
                , []
                )

            else
                ( setForm "sysKind" "inverter" model, Cmd.none, [] )

        PickStation id ->
            if Catalog.stationById id |> Maybe.map (\st -> not (acFits model st.ac)) |> Maybe.withDefault False then
                ( model, Cmd.none, [] )

            else
                ( model |> setForm "sysKind" "station" |> setForm "stationModel" id, Cmd.none, [] )

        UseKit invId batId p b ->
            ( { model | panels = clamp 0 200 p, batteries = clamp 0 100 b }
                |> setForm "sysKind" "inverter"
                |> setForm "invModel" invId
                |> setForm "invUnits" "1"
                |> withBattery batId
                |> onToCustomize
            , Cmd.none
            , []
            )

        UseStation id p ->
            ( { model | panels = clamp 0 200 p } |> setForm "sysKind" "station" |> setForm "stationModel" id |> onToCustomize, Cmd.none, [] )

        UsePlan p b ->
            ( { model | panels = clamp 0 200 p, batteries = clamp 0 100 b }
                |> setForm "sysKind" "inverter"
                |> setForm "invUnits" ""
                |> onToCustomize
            , Cmd.none
            , []
            )

        SetOutlets v ->
            ( model |> setForm "outlets" v |> fitInverter, Cmd.none, [] )

        Save token ->
            if token == model.saveToken then
                ( model, Api.sendJson "PUT" "/api/planner/offgrid" (E.object [ ( "plan", encodePlan model ) ]) (D.succeed ()) Saved, [] )

            else
                ( model, Cmd.none, [] )

        Saved _ ->
            ( model, Cmd.none, [] )

        Reset ->
            let
                ( fresh, _ ) =
                    init shared
            in
            ( { fresh | loaded = True, currency = model.currency, settingsPrice = model.settingsPrice, saveToken = model.saveToken, savedJson = "" }, Cmd.none, [] )

        ToggleTip id ->
            ( { model
                | openTip =
                    if model.openTip == id then
                        ""

                    else
                        id
              }
            , Cmd.none
            , []
            )

        AskReset b ->
            ( { model | confirmReset = b }, Cmd.none, [] )

        CopyList txt ->
            ( { model | copied = True }
            , Cmd.batch
                [ Ports.js (E.object [ ( "kind", E.string "offgrid.copy" ), ( "text", E.string txt ) ])
                , Process.sleep 2500 |> Task.perform (\_ -> CopiedDone)
                ]
            , []
            )

        CopiedDone ->
            ( { model | copied = False }, Cmd.none, [] )

        PrintList ->
            ( model, Ports.js (E.object [ ( "kind", E.string "offgrid.print" ) ]), [] )


readNext : Model -> ( Model, Cmd Msg, List Effect )
readNext model =
    case model.queue of
        [] ->
            ( model, Cmd.none, [] )

        file :: rest ->
            -- the browser reads it first (pdf.js / OCR, js/islands/offgrid.js); see FromJs
            ( { model | queue = rest, billRead = Loading, billStage = ( "start", 0 ), billFile = Just file }
            , Task.perform (BillAsUrl file) (File.toUrl file)
            , []
            )


{-| The browser found no months: ask the server (Claude or a local Ollama model, when set up).
-}
billOnServer : File -> Model -> ( Model, Cmd Msg, List Effect )
billOnServer file model =
    ( { model | billStage = ( "server", 0 ) }
    , Api.request "POST" ("/api/planner/bills/read?filename=" ++ Url.percentEncode (File.name file)) (Http.fileBody file) billReadDecoder BillFromServer
    , []
    )


billReadDecoder : D.Decoder BillRead
billReadDecoder =
    D.map5 BillRead
        (D.field "months" (D.list (D.map3 Sim.Bill (D.field "month" D.string) (D.field "kwh" D.float) (D.oneOf [ D.field "paid" (D.nullable D.float), D.succeed Nothing ]))))
        (D.oneOf [ D.field "tariff" (D.nullable D.float), D.succeed Nothing ])
        (D.oneOf [ D.field "gridMinKwh" (D.nullable D.float), D.succeed Nothing ])
        (D.oneOf [ D.field "utility" (D.nullable D.string), D.succeed Nothing ])
        (D.oneOf [ D.field "warnings" (D.list D.string), D.succeed [] ])


climateDecoder : D.Decoder Climate
climateDecoder =
    D.map4 Climate
        (D.field "days" (D.list (D.map2 Sim.Day (D.field "date" D.string) (D.field "sunKwhM2" D.float))))
        (D.field "months"
            (D.list
                (D.map6 ClimateMonth
                    (D.field "month" D.string)
                    (D.oneOf [ D.field "avgSunKwhM2" D.float, D.succeed 0 ])
                    (D.oneOf [ D.field "sunshineHours" (D.nullable D.float), D.succeed Nothing ])
                    (D.oneOf [ D.field "cloudyDays" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "rainMm" D.float, D.succeed 0 ])
                    (D.oneOf [ D.field "tempC" (D.nullable D.float), D.succeed Nothing ])
                )
            )
        )
        (D.oneOf
            [ D.field "worstCloudyStreak" (D.nullable (D.map3 (\d fr to -> { days = d, from = fr, to = to }) (D.field "days" D.int) (D.field "from" D.string) (D.field "to" D.string)))
            , D.succeed Nothing
            ]
        )
        (D.oneOf [ D.field "unavailableMonths" (D.list D.string), D.succeed [] ])



-- TEXT AND NUMBERS


{-| Translated text; the English given here when the key is missing.
-}
tr : Shared -> String -> String -> String
tr shared key english =
    let
        v =
            Shared.t shared key
    in
    if v == key then
        english

    else
        v


trv : Shared -> String -> String -> List ( String, String ) -> String
trv shared key english vars =
    List.foldl (\( k, v ) acc -> String.replace ("{" ++ k ++ "}") v acc) (tr shared key english) vars
        |> singular


{-| "1 painéis" → "1 painel": the texts say a count in the plural; one is singular.
-}
singular : String -> String
singular =
    Regex.replace oneOf
        (\m ->
            case m.submatches of
                [ before, Just word ] ->
                    Maybe.withDefault "" before ++ "1 " ++ singularWord word

                _ ->
                    m.match
        )


oneOf : Regex.Regex
oneOf =
    Regex.fromString "(^|[^0-9.,])1 (painéis|baterias|panels|batteries|inversores|inverters|meses|months|dias|days)\\b"
        |> Maybe.withDefault Regex.never


singularWord : String -> String
singularWord w =
    case w of
        "painéis" ->
            "painel"

        "baterias" ->
            "bateria"

        "panels" ->
            "panel"

        "batteries" ->
            "battery"

        "inversores" ->
            "inversor"

        "inverters" ->
            "inverter"

        "meses" ->
            "mês"

        "months" ->
            "month"

        "dias" ->
            "dia"

        "days" ->
            "day"

        _ ->
            w


isPt : Shared -> Bool
isPt shared =
    Shared.t shared "offgrid.lang" == "pt"


groupThousands : String -> String -> String
groupThousands sep digits =
    let
        go s =
            if String.length s <= 3 then
                s

            else
                go (String.dropRight 3 s) ++ sep ++ String.right 3 s
    in
    go digits


fmtNum : Shared -> Int -> Float -> String
fmtNum shared decimals v =
    let
        ( thou, dec ) =
            if isPt shared then
                ( ".", "," )

            else
                ( ",", "." )

        scaled =
            round (abs v * toFloat (10 ^ decimals))

        intPart =
            scaled // (10 ^ decimals)

        frac =
            String.padLeft decimals '0' (String.fromInt (modBy (10 ^ decimals) scaled))

        sign =
            if v < 0 && scaled /= 0 then
                "-"

            else
                ""
    in
    sign
        ++ groupThousands thou (String.fromInt intPart)
        ++ (if decimals > 0 then
                dec ++ frac

            else
                ""
           )


money : Shared -> Model -> Float -> String
money shared model v =
    model.currency
        ++ " "
        ++ fmtNum shared
            (if abs v >= 100 then
                0

             else
                2
            )
            v


kwhText : Shared -> Float -> String
kwhText shared v =
    fmtNum shared 0 v ++ " kWh"


wattsText : Shared -> Float -> String
wattsText shared w =
    if w >= 1000 then
        fmtNum shared 1 (w / 1000) ++ " kW"

    else
        fmtNum shared 0 w ++ " W"


monthLabel : Shared -> String -> String
monthLabel shared month =
    let
        names =
            if isPt shared then
                [ "jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez" ]

            else
                [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]
    in
    case String.split "-" month |> List.map String.toInt of
        [ Just y, Just m ] ->
            (List.drop (m - 1) names |> List.head |> Maybe.withDefault "?") ++ "/" ++ String.right 2 (String.fromInt y)

        _ ->
            month



-- VIEW


levels : List ( Int, String, String )
levels =
    [ ( 1, "🧾", "bills" ), ( 2, "🏠", "house" ), ( 3, "⚡", "outlets" ), ( 4, "☀️", "sun" ), ( 5, "💰", "budget" ), ( 6, "🔆", "panels" ), ( 7, "🔌", "inverter" ), ( 8, "🔋", "batteries" ), ( 9, "🗺️", "journey" ) ]


levelTitle : Shared -> String -> String
levelTitle shared key =
    case key of
        "bills" ->
            tr shared "offgrid.level.bills" "Your bills"

        "house" ->
            tr shared "offgrid.level.house" "Your house"

        "outlets" ->
            tr shared "offgrid.level.outlets" "Your outlets"

        "sun" ->
            tr shared "offgrid.level.sun" "Your sun"

        "budget" ->
            tr shared "offgrid.level.budget" "Budget"

        "panels" ->
            tr shared "offgrid.level.panels" "Panels"

        "batteries" ->
            tr shared "offgrid.level.batteries" "Batteries"

        "inverter" ->
            tr shared "offgrid.level.inverter" "Inverter"

        _ ->
            tr shared "offgrid.level.journey" "Your journey"


view : Shared -> Model -> Html Msg
view shared model =
    let
        result =
            current model
    in
    div [ class "og-page", testid "og-root" ]
        [ if shared.standalone then
            text ""

          else
            PlannerTabs.view shared True
        , div [ class "og-head" ]
            [ div []
                [ h2 [ class "og-title" ] [ text (tr shared "offgrid.title" "Off-grid Start") ]
                , p [ class "og-sub" ] [ text (tr shared "offgrid.subtitle" "From your electricity bills to your own solar system, one level at a time.") ]
                ]
            , div [ class "og-head-actions" ]
                [ a [ href (issueTemplate ""), HA.target "_blank", HA.rel "noopener", class "og-btn og-btn-ghost og-issues-link", testid "og-issues-link" ]
                    [ text ("🐞 " ++ tr shared "offgrid.issues" "Problems?") ]
                , a [ href "https://github.com/mateusfreira/nun-solar-open/fork", HA.target "_blank", HA.rel "noopener", class "og-btn og-btn-ghost og-issues-link", HA.title (tr shared "offgrid.forkHint" "The planner is open source: copy it to your GitHub and make it yours"), testid "og-fork-link" ]
                    [ text ("🍴 " ++ tr shared "offgrid.fork" "Fork it") ]
                , resetControl shared model
                ]
            ]
        , stepper shared model
        , div [ class "og-progress", testid "og-progress" ]
            [ div [ class "og-progress-fill", HA.style "width" (String.fromFloat (toFloat (model.level - 1) / 8 * 100) ++ "%") ] [] ]
        , substeps shared model
        , div [ class "og-layout" ]
            [ div [ class "og-left" ]
                [ scene shared model result
                , meter shared model result
                , badges shared model result
                ]
            , div [ class "og-right" ]
                [ navAt "-top" shared model
                , levelBody shared model result
                , if model.level >= 5 then
                    warnings shared

                  else
                    text ""
                , navAt "" shared model
                ]
            ]
        ]


{-| The four big steps on top; the levels (sub-steps) of the active one below.
The levels keep their numbers 1–9 (saved plans, links and tests use them).
-}
groups : List { n : Int, icon : String, key : String, levels : List Int }
groups =
    [ { n = 1, icon = "🏠", key = "home", levels = [ 1, 2, 3, 4 ] }
    , { n = 2, icon = "💰", key = "budget", levels = [ 5 ] }
    , { n = 3, icon = "🔧", key = "gear", levels = [ 6, 7, 8 ] }
    , { n = 4, icon = "🗺️", key = "plan", levels = [ 9 ] }
    ]


groupTitle : Shared -> String -> String
groupTitle shared key =
    case key of
        "home" ->
            tr shared "offgrid.group.home" "Your house"

        "budget" ->
            tr shared "offgrid.group.budget" "Budget"

        "gear" ->
            tr shared "offgrid.group.gear" "Equipment"

        _ ->
            tr shared "offgrid.group.plan" "Your plan"


subTitle : Shared -> String -> String
subTitle shared key =
    case key of
        "bills" ->
            tr shared "offgrid.sub.bills" "Bills"

        "house" ->
            tr shared "offgrid.sub.house" "Appliances"

        "outlets" ->
            tr shared "offgrid.sub.outlets" "Outlets"

        "sun" ->
            tr shared "offgrid.sub.sun" "Sun"

        "panels" ->
            tr shared "offgrid.sub.panels" "Panels"

        "inverter" ->
            tr shared "offgrid.sub.inverter" "Inverter"

        "batteries" ->
            tr shared "offgrid.sub.batteries" "Batteries"

        _ ->
            levelTitle shared key


groupOf : Int -> { n : Int, icon : String, key : String, levels : List Int }
groupOf level =
    groups |> List.filter (\g -> List.member level g.levels) |> List.head |> Maybe.withDefault { n = 1, icon = "🏠", key = "home", levels = [ 1 ] }


stepper : Shared -> Model -> Html Msg
stepper shared model =
    div [ class "og-stepper", testid "og-stepper" ]
        (List.map
            (\g ->
                let
                    first =
                        List.head g.levels |> Maybe.withDefault 1

                    last =
                        List.reverse g.levels |> List.head |> Maybe.withDefault first

                    active =
                        List.member model.level g.levels
                in
                button
                    [ classList [ ( "og-step", True ), ( "is-active", active ), ( "is-done", last < model.unlocked || last < model.level ), ( "is-locked", first > model.unlocked ) ]
                    , onClick (GoLevel first)
                    , disabled (first > model.unlocked)
                    , testid ("og-group-" ++ String.fromInt g.n)
                    , HA.attribute "data-levels" (String.join "," (List.map String.fromInt g.levels))
                    ]
                    [ span [ class "og-step-icon" ] [ text g.icon ]
                    , span [ class "og-step-name" ] [ text (String.fromInt g.n ++ ". " ++ groupTitle shared g.key) ]
                    ]
            )
            groups
        )


{-| The levels inside the active step, as small pills (none when the step has one).
-}
substeps : Shared -> Model -> Html Msg
substeps shared model =
    let
        g =
            groupOf model.level
    in
    if List.length g.levels < 2 then
        text ""

    else
        div [ class "og-substeps", testid "og-substeps" ]
            (List.indexedMap
                (\i n ->
                    let
                        ( _, icon, key ) =
                            levels |> List.filter (\( m, _, _ ) -> m == n) |> List.head |> Maybe.withDefault ( n, "", "" )
                    in
                    button
                        [ classList [ ( "og-substep", True ), ( "is-active", n == model.level ), ( "is-done", n < model.unlocked && n /= model.level ), ( "is-locked", n > model.unlocked ) ]
                        , onClick (GoLevel n)
                        , disabled (n > model.unlocked)
                        , testid ("og-level-" ++ String.fromInt n)
                        ]
                        [ span [ class "og-substep-icon" ] [ text icon ]
                        , span [] [ text (String.fromInt g.n ++ "." ++ String.fromInt (i + 1) ++ " " ++ subTitle shared key) ]
                        ]
                )
                g.levels
            )


{-| Back / Next: above the level (suffix "-top" on the test ids) and below it,
so nobody has to scroll to the end to go on.
-}
navAt : String -> Shared -> Model -> Html Msg
navAt suffix shared model =
    div [ classList [ ( "og-nav", True ), ( "og-nav-top", suffix /= "" ) ], testid ("og-nav" ++ suffix) ]
        [ if model.level > 1 then
            button [ class "og-btn og-btn-ghost", onClick Back, testid ("og-back" ++ suffix) ] [ text ("← " ++ tr shared "offgrid.back" "Back") ]

          else
            span [] []
        , if model.level < 9 then
            div [ class "og-next-wrap" ]
                [ if canLeave model model.level then
                    text ""

                  else
                    span [ class "og-hint", testid ("og-next-hint" ++ suffix) ]
                        [ text
                            (if model.level == 3 then
                                tr shared "offgrid.next.needOutlets" "Pick your outlets' voltage to go on."

                             else if model.level == 7 then
                                tr shared "offgrid.next.needInverter" "A solar system needs an inverter: pick one (or type its power) to go on."

                             else
                                tr shared "offgrid.next.needBill" "Add at least one month with its kWh to go on."
                            )
                        ]
                , button [ class "og-btn og-btn-primary", onClick Next, disabled (not (canLeave model model.level)), testid ("og-next" ++ suffix) ]
                    [ text (tr shared "offgrid.next" "Next level" ++ " →") ]
                ]

          else
            span [] []
        ]


levelBody : Shared -> Model -> Sim.Result -> Html Msg
levelBody shared model result =
    -- keyed by level: a new level is a new card, so its slide-in animation
    -- runs again (from the right on Next, from the left on Back)
    Keyed.node "div"
        [ class "og-stage" ]
        [ ( String.fromInt model.level
          , levelCard shared model result
          )
        ]


levelCard : Shared -> Model -> Sim.Result -> Html Msg
levelCard shared model result =
    div [ class "og-card og-level-card", HA.attribute "data-dir" model.dir, testid ("og-body-" ++ String.fromInt model.level) ]
        (case model.level of
            1 ->
                billsLevel shared model result

            2 ->
                houseLevel shared model

            3 ->
                outletsLevel shared model

            4 ->
                sunLevel shared model

            5 ->
                budgetLevel shared model

            6 ->
                panelsLevel shared model result

            7 ->
                inverterLevel shared model

            8 ->
                batteriesLevel shared model result

            _ ->
                journeyLevel shared model result
        )


field : String -> String -> List (Html.Attribute Msg) -> Html Msg -> Html Msg
field id_ lbl attrs control =
    label (class "og-field" :: attrs) [ span [ class "og-field-label" ] [ text lbl ], control ]
        |> (\h -> div [ class "og-field-wrap", testid ("og-field-" ++ id_) ] [ h ])


numInput : Shared -> Model -> String -> String -> Html Msg
numInput shared model key ph =
    numBox shared model { key = key, ph = ph, tid = "og-input-" ++ key }


{-| A number box people can type in their own way: "13.872", "13872", "R$ 13.872,50".
Money shows the currency inside the box; under it, what was understood, or what is wrong.
-}
numBox : Shared -> Model -> { key : String, ph : String, tid : String } -> Html Msg
numBox shared model o =
    let
        r =
            raw o.key model

        kind =
            kindOf o.key

        bad =
            String.trim r /= "" && Num.parse kind r == Nothing

        isMoney =
            isMoneyKey o.key
    in
    div [ class "og-num" ]
        [ div [ classList [ ( "og-num-box", True ), ( "is-money", isMoney ), ( "is-bad", bad ) ] ]
            [ if isMoney then
                span [ class "og-num-cur", HA.attribute "aria-hidden" "true" ] [ text model.currency ]

              else
                text ""
            , input
                [ type_ "text"
                , HA.attribute "inputmode" "decimal"
                , HA.attribute "autocomplete" "off"
                , HA.attribute "aria-invalid" (if bad then "true" else "false")
                , value r
                , placeholder o.ph
                , onInput (SetField o.key)
                , onBlur (TidyField o.key)
                , testid o.tid
                ]
                []
            ]
        , readBack shared model kind isMoney r
        ]


{-| Under a number box: "= R$ 13.872" when the text could be read more than one way,
or how to type it when it can't be read at all.
-}
readBack : Shared -> Model -> Num.Kind -> Bool -> String -> Html msg
readBack shared model kind isMoney r =
    case ( String.trim r, Num.parse kind r ) of
        ( "", _ ) ->
            text ""

        ( _, Nothing ) ->
            span [ class "og-num-bad", testid "og-num-bad" ]
                [ text ("⚠️ " ++ trv shared "offgrid.num.bad" "I can't read this number. Type only digits, like {ex}" [ ( "ex", fmtNum shared 2 13872.5 ) ]) ]

        ( trimmed, Just v ) ->
            let
                shown =
                    (if isMoney then
                        model.currency ++ " "

                     else
                        ""
                    )
                        ++ tidyNum shared kind (String.fromFloat v)
            in
            if kind == Num.Amount && tidyNum shared kind r /= trimmed then
                span [ class "og-num-read", testid "og-num-read" ] [ text (trv shared "offgrid.num.read" "= {v}" [ ( "v", shown ) ]) ]

            else
                text ""



-- level 1


billsLevel : Shared -> Model -> Sim.Result -> List (Html Msg)
billsLevel shared model result =
    let
        tariff =
            tariffInfo model

        bills =
            validBills model
    in
    [ h3 [] [ text ("🧾 " ++ tr shared "offgrid.bills.title" "Your electricity bills") ]
    , p [ class "og-hint" ] [ text (tr shared "offgrid.bills.hintShort" "A photo or PDF of one bill is usually enough: most bills print the last 12 months.") ]
    , div [ class "og-upload" ]
        [ button [ class "og-btn og-btn-primary", onClick PickBills, testid "og-upload-bill" ] [ text ("📷 " ++ tr shared "offgrid.bills.upload" "Read bill photos or PDFs") ]
        , case model.billRead of
            Loading ->
                span [ class "og-scanning", testid "og-bill-reading", HA.attribute "data-stage" (Tuple.first model.billStage) ]
                    [ text
                        (case model.billStage of
                            ( "pdf", _ ) ->
                                tr shared "offgrid.bills.readingPdf" "Reading the PDF…"

                            ( "ocr-load", _ ) ->
                                tr shared "offgrid.bills.ocrLoading" "Getting the text reader ready…"

                            ( "ocr", pct ) ->
                                trv shared "offgrid.bills.ocr" "Recognizing text… {pct}%" [ ( "pct", String.fromInt pct ) ]

                            ( "server", _ ) ->
                                tr shared "offgrid.bills.readingServer" "Asking the AI model to read it…"

                            _ ->
                                tr shared "offgrid.bills.reading" "Scanning the bill…"
                        )
                    ]

            Failed e ->
                span [ class "og-error", testid "og-bill-error" ] [ text e ]

            Loaded r ->
                span [ class "og-ok", testid "og-bill-read" ]
                    (text
                        (trv shared "offgrid.bills.read" "Read {n} months{utility}." [ ( "n", String.fromInt (List.length r.months) ), ( "utility", Maybe.map (\u -> " · " ++ u) r.utility |> Maybe.withDefault "" ) ])
                        :: (case r.gridMinKwh of
                                Just g ->
                                    [ span [ class "og-bill-phase", testid "og-bill-phase", HA.attribute "data-grid-min" (String.fromFloat g) ]
                                        [ text
                                            (" "
                                                ++ (if g >= 100 then
                                                        tr shared "offgrid.bills.phaseTri" "Three-phase connection (100 kWh minimum)."

                                                    else if g >= 50 then
                                                        tr shared "offgrid.bills.phaseBi" "Two-phase connection (50 kWh minimum)."

                                                    else
                                                        tr shared "offgrid.bills.phaseMono" "Single-phase connection (30 kWh minimum)."
                                                   )
                                            )
                                        ]
                                    ]

                                Nothing ->
                                    []
                           )
                        ++ List.map (\w -> span [ class "og-bill-warning", testid "og-bill-warning" ] [ text (" " ++ tr shared w w) ]) r.warnings
                    )

            Idle ->
                text ""
        ]
    , if model.billsOpen then
        div [ class "og-bills-edit", testid "og-bills-table" ]
            [ div [ class "og-bill-table" ]
                (div [ class "og-bill-row og-bill-head" ]
                    [ span [] [ text (tr shared "offgrid.bills.month" "Month") ]
                    , span [] [ text (tr shared "offgrid.bills.kwh" "kWh used") ]
                    , span [] [ text (trv shared "offgrid.bills.paid" "Paid ({cur}, optional)" [ ( "cur", model.currency ) ]) ]
                    , span [] []
                    ]
                    :: List.indexedMap
                        (\idx b ->
                            div [ classList [ ( "og-bill-row", True ), ( "from-bill", b.fromBill ) ], testid "og-bill-row" ]
                                [ monthPicker shared model idx b.month
                                , input [ type_ "text", HA.attribute "inputmode" "decimal", value b.kwh, placeholder "kWh", onInput (BillKwh idx), onBlur (TidyBill idx), classList [ ( "is-bad", String.trim b.kwh /= "" && parseNum b.kwh == Nothing ) ], testid "og-bill-kwh" ] []
                                , input [ type_ "text", HA.attribute "inputmode" "decimal", value b.paid, placeholder "—", onInput (BillPaid idx), onBlur (TidyBill idx), classList [ ( "is-bad", String.trim b.paid /= "" && parseNum b.paid == Nothing ) ], testid "og-bill-paid" ] []
                                , button [ class "og-icon-btn", onClick (RemoveBill idx), HA.title (tr shared "offgrid.remove" "Remove"), testid "og-bill-remove" ] [ text "✕" ]
                                , if b.fromBill then
                                    span [ class "og-chip" ] [ text (tr shared "offgrid.bills.fromBill" "read from bill · check it") ]

                                  else
                                    text ""
                                ]
                        )
                        model.bills
                )
            , div [ class "og-add-row" ]
                [ button [ class "og-btn", onClick AddBill, testid "og-add-bill" ] [ text ("+ " ++ tr shared "offgrid.bills.add" "Add a month") ]
                , button [ class "og-btn", onClick AddLast12, testid "og-add-12" ] [ text ("🗓️ " ++ tr shared "offgrid.bills.add12" "The last 12 months") ]
                ]
            , button [ class "og-link", onClick (OpenBills False), testid "og-bills-done" ] [ text ("✓ " ++ tr shared "offgrid.bills.done" "Done") ]
            ]

      else if List.isEmpty bills then
        button [ class "og-btn og-btn-ghost", onClick (OpenBills True), testid "og-type-bills" ] [ text ("✏️ " ++ tr shared "offgrid.bills.type" "Or type the kWh of each month") ]

      else
        div [ class "og-bills-summary", testid "og-bills-summary", HA.attribute "data-months" (String.fromInt (List.length bills)) ]
            [ span []
                [ text
                    (trv shared
                        "offgrid.bills.summary"
                        "{n} months · {kwh} a month on average"
                        [ ( "n", String.fromInt (List.length bills) )
                        , ( "kwh", kwhText shared (List.sum (List.map .kwh bills) / toFloat (List.length bills)) )
                        ]
                    )
                ]
            , button [ class "og-link", onClick (OpenBills True), testid "og-edit-bills" ] [ text ("✏️ " ++ tr shared "offgrid.bills.edit" "See or fix the months") ]
            ]
    , if List.isEmpty bills then
        text ""

      else
        Bars.view
            { testid = "og-bills-chart"
            , labels = List.map (.month >> monthLabel shared) result.months
            , series = [ { name = tr shared "offgrid.bills.cost" "Bill", color = "#ef4444", values = List.map .billBefore result.months } ]
            , format = money shared model
            , height = 220
            }
    , div [ class "og-grid2" ]
        [ field "tariff"
            (trv shared "offgrid.bills.tariff" "Price per kWh ({cur})" [ ( "cur", model.currency ) ])
            []
            (numBox shared model { key = "tariff", ph = fmtNum shared 2 tariff.value, tid = "og-tariff" })
        , p [ class "og-hint" ]
            [ text
                (case tariff.source of
                    "bills" ->
                        trv shared "offgrid.bills.tariffFromBills" "From your bills: {v} per kWh." [ ( "v", money shared model tariff.value ) ]

                    "settings" ->
                        tr shared "offgrid.bills.tariffFromSettings" "From Settings (electricity price)."

                    "typed" ->
                        ""

                    _ ->
                        tr shared "offgrid.bills.tariffDefault" "Type the price, or add the amount paid to your months."
                )
            ]
        ]
    ]



{-| The connection to the grid (single-, two- or three-phase): it sets the
utility's monthly minimum, and it hints at the outlets.
-}
connectionView : Shared -> Model -> Html Msg
connectionView shared model =
    div [ class "og-connection", testid "og-connection" ]
        [ h4 [] [ text (tr shared "offgrid.grid.title" "Your connection to the grid") ]
        , p [ class "og-hint" ] [ text (tr shared "offgrid.grid.hint" "Utilities charge a minimum every month, even if you use nothing (in Brazil: 30 kWh single-phase, 50 kWh two-phase, 100 kWh three-phase). It is on your bill.") ]
        , div [ class "og-choices", testid "og-grid-min" ]
            (List.map
                (\( v, lbl ) ->
                    button [ classList [ ( "og-choice", True ), ( "is-on", model.gridMin == v ) ], onClick (SetGridMin v), testid ("og-grid-min-" ++ v) ] [ text lbl ]
                )
                [ ( "30", tr shared "offgrid.grid.mono" "30 kWh · single-phase" )
                , ( "50", tr shared "offgrid.grid.bi" "50 kWh · two-phase" )
                , ( "100", tr shared "offgrid.grid.tri" "100 kWh · three-phase" )
                , ( "custom", tr shared "offgrid.grid.custom" "Other" )
                ]
            )
        , if model.gridMin == "custom" then
            field "gridMinCustom" (tr shared "offgrid.grid.customKwh" "Minimum (kWh per month)") [] (numInput shared model "gridMinCustom" "50")

          else
            text ""
        ]


{-| Keep the grid as a backup (and pay its minimum), or cancel it.
-}
keepGridView : Shared -> Model -> Html Msg
keepGridView shared model =
    div [ class "og-choices", testid "og-keep-grid" ]
        [ button [ classList [ ( "og-choice", True ), ( "is-on", model.keepGrid ) ], onClick (SetKeepGrid True), testid "og-keep-grid-yes" ]
            [ text (tr shared "offgrid.grid.keep" "Keep the grid as a backup (always pay the minimum)") ]
        , button [ classList [ ( "og-choice", True ), ( "is-on", not model.keepGrid ) ], onClick (SetKeepGrid False), testid "og-keep-grid-no" ]
            [ text (tr shared "offgrid.grid.cancel" "Cancel the grid") ]
        ]


{-| A month button that opens a calendar of months: the year with ‹ ›, then the
twelve months. Future months cannot be picked; months already on the list are
marked. No typing, every browser.
-}
monthPicker : Shared -> Model -> Int -> String -> Html Msg
monthPicker shared model idx month =
    let
        ( thisYear, thisMonth ) =
            today shared

        ( y, m ) =
            splitMonth month

        names =
            if isPt shared then
                [ "jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez" ]

            else
                [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]

        label_ =
            case ( y, m ) of
                ( Just yy, Just mm ) ->
                    (List.drop (mm - 1) names |> List.head |> Maybe.withDefault "?") ++ " " ++ String.fromInt yy

                _ ->
                    tr shared "offgrid.bills.pickMonth" "Pick the month"

        taken =
            List.map .month model.bills
    in
    div [ class "og-month" ]
        [ button
            [ classList [ ( "og-month-btn", True ), ( "is-empty", y == Nothing || m == Nothing ) ]
            , onClick (OpenPicker idx)
            , testid "og-bill-month"
            , HA.attribute "data-month" month
            , type_ "button"
            ]
            [ span [] [ text ("📅 " ++ label_) ], span [ class "og-month-caret" ] [ text "▾" ] ]
        , case model.picker of
            Just pk ->
                if pk.row == idx then
                    div []
                        [ div [ class "og-mp-backdrop", onClick ClosePicker ] []
                        , div [ class "og-mp", testid "og-mp" ]
                            [ div [ class "og-mp-head" ]
                                [ button [ class "og-icon-btn", onClick (PickerYear -1), testid "og-mp-prev", type_ "button" ] [ text "‹" ]
                                , strong [ testid "og-mp-year" ] [ text (String.fromInt pk.year) ]
                                , button [ class "og-icon-btn", onClick (PickerYear 1), disabled (pk.year >= thisYear), testid "og-mp-next", type_ "button" ] [ text "›" ]
                                ]
                            , div [ class "og-mp-grid" ]
                                (List.indexedMap
                                    (\k n ->
                                        let
                                            key =
                                                monthKey pk.year (k + 1)

                                            future =
                                                pk.year > thisYear || (pk.year == thisYear && k + 1 > thisMonth)
                                        in
                                        button
                                            [ classList [ ( "og-mp-m", True ), ( "is-current", key == month ), ( "is-taken", key /= month && List.member key taken ) ]
                                            , onClick (BillMonth idx key)
                                            , disabled future
                                            , testid ("og-mp-m-" ++ String.fromInt (k + 1))
                                            , type_ "button"
                                            ]
                                            [ text n ]
                                    )
                                    names
                                )
                            ]
                        ]

                else
                    text ""

            Nothing ->
                text ""
        ]



-- level 2


houseLevel : Shared -> Model -> List (Html Msg)
houseLevel shared model =
    let
        peak =
            peakOf model

        estimated =
            Sim.estimatePeak (baseLoadW model) (simAppliances model) Nothing
    in
    [ h3 [] [ text ("🏠 " ++ tr shared "offgrid.house.title" "The big loads in your house") ]
    , p [ class "og-hint" ] [ text (tr shared "offgrid.house.hint" "Your total use decides panels and batteries; your peak (what runs at the same time) decides the inverter. Tap only the big ones: small things are counted as one base load.") ]
    , div [ class "og-tiles" ]
        (List.map (applianceTile shared model) catalog)
    , h3 [] [ text ("🔌 " ++ tr shared "offgrid.loads.title" "Always on and small things") ]
    , p [ class "og-hint" ] [ text (tr shared "offgrid.loads.hint" "The fridge, the internet and the TV are small, but they run for hours, some all night: they decide the batteries more than the peak.") ]
    , div [ class "og-tiles", testid "og-small-tiles" ]
        (List.map (applianceTile shared model) smallCatalog)
    , let
        sl =
            smallLoad model
      in
      if sl.any then
        p [ class "og-small-total", testid "og-small-total" ]
            [ text
                (trv shared
                    "offgrid.loads.total"
                    "Small things: {w} if all on at once · about {kwh} kWh a day · {night} kWh through the night (always-on ones)."
                    [ ( "w", wattsText shared sl.watts ), ( "kwh", fmtNum shared 1 sl.kwhDay ), ( "night", fmtNum shared 1 sl.nightKwh ) ]
                )
            ]

      else
        text ""
    , div [ class "og-grid2" ]
        [ div [ class "og-choices" ]
            [ button [ classList [ ( "og-choice", True ), ( "is-on", model.acInverter ) ], onClick (SetAcInverter True), testid "og-ac-inverter" ] [ text (tr shared "offgrid.house.acInverter" "My ACs are inverter models") ]
            , button [ classList [ ( "og-choice", True ), ( "is-on", not model.acInverter ) ], onClick (SetAcInverter False), testid "og-ac-regular" ] [ text (tr shared "offgrid.house.acRegular" "Regular ACs (strong start-up kick)") ]
            ]
        , field "baseLoad"
            (tr shared "offgrid.house.base" "The rest of the house (W): lights, fridge, TV…")
            []
            (numBox shared model { key = "baseLoad", ph = fmtNum shared 0 (baseLoadW model), tid = "og-base-load" })
        ]
    , h3 [] [ text ("⚡ " ++ tr shared "offgrid.peak.title" "Your peak") ]
    , div [ class "og-choices" ]
        [ button [ classList [ ( "og-choice", True ), ( "is-on", not model.peakMeasured ) ], onClick (SetPeakMeasured False), testid "og-peak-estimate" ] [ text (tr shared "offgrid.peak.estimate" "Estimate it for me") ]
        , button [ classList [ ( "og-choice", True ), ( "is-on", model.peakMeasured ) ], onClick (SetPeakMeasured True), testid "og-peak-measured" ] [ text (tr shared "offgrid.peak.measured" "I measured it") ]
        ]
    , if model.peakMeasured then
        div []
            [ field "measuredPeak" (tr shared "offgrid.peak.measuredW" "Measured peak (W)") [] (numBox shared model { key = "measuredPeak", ph = fmtNum shared 0 estimated.watts, tid = "og-measured-peak" })
            , p [ class "og-hint" ] [ text (tr shared "offgrid.peak.howto" "How to measure: a clamp meter on the main cable while the shower, ACs and oven run; the utility's smart meter; or the app of an inverter you already have.") ]
            ]

      else
        text ""
    , div [ class "og-peak", testid "og-peak", HA.attribute "data-w" (String.fromFloat peak.watts) ]
        [ div [ class "og-peak-bar" ] [ div [ class "og-peak-fill", HA.style "width" (String.fromFloat (min 100 (peak.watts / 200)) ++ "%") ] [] ]
        , strong []
            [ text
                (trv shared
                    "offgrid.peak.value"
                    "About {peak} at the same time, {surge} for a few seconds when a motor starts."
                    [ ( "peak", wattsText shared peak.watts ), ( "surge", wattsText shared peak.surgeWatts ) ]
                )
            ]
        ]
    , swapTips shared model
    ]


applianceTile : Shared -> Model -> { c | kind : String, icon : String, name : String, watts : Float } -> Html Msg
applianceTile shared model c =
    let
        row =
            List.filter (\a -> a.kind == c.kind) model.appliances |> List.head |> Maybe.withDefault { kind = c.kind, count = 0, watts = String.fromFloat c.watts }
    in
    div [ classList [ ( "og-tile", True ), ( "is-on", row.count > 0 ) ], testid ("og-appliance-" ++ c.kind), HA.attribute "data-count" (String.fromInt row.count) ]
        [ button [ class "og-tile-main", onClick (ApplianceCount c.kind (row.count + 1)), testid ("og-appliance-add-" ++ c.kind) ]
            [ span [ class "og-tile-icon" ] [ text c.icon ]
            , span [ class "og-tile-name" ] [ text (tr shared ("offgrid.appliance." ++ c.kind) c.name) ]
            ]
        , if row.count > 0 then
            div [ class "og-tile-controls" ]
                [ button [ class "og-icon-btn", onClick (ApplianceCount c.kind (row.count - 1)), testid ("og-appliance-minus-" ++ c.kind) ] [ text "−" ]
                , strong [] [ text ("× " ++ String.fromInt row.count) ]
                , button [ class "og-icon-btn", onClick (ApplianceCount c.kind (row.count + 1)) ] [ text "+" ]
                , input [ class "og-tile-watts", type_ "text", HA.attribute "inputmode" "decimal", value row.watts, onInput (ApplianceWatts c.kind), HA.title "W" ] []
                , span [ class "og-unit" ] [ text "W" ]
                ]

          else
            span [ class "og-tile-watts-label" ] [ text (wattsText shared c.watts) ]
        ]


swapTips : Shared -> Model -> Html Msg
swapTips shared model =
    let
        count kind =
            List.filter (\a -> a.kind == kind) model.appliances |> List.head |> Maybe.map .count |> Maybe.withDefault 0

        watts kind =
            List.filter (\a -> a.kind == kind) model.appliances |> List.head |> Maybe.andThen (.watts >> parseNum) |> Maybe.withDefault 0

        acs =
            List.filter (\a -> a.count > 0 && (catalogFor a.kind |> Maybe.map .isAc |> Maybe.withDefault False)) model.appliances

        tips =
            List.filterMap identity
                [ if count "shower" > 0 then
                    Just (trv shared "offgrid.tip.shower" "🚿 → ☀️ A solar water heater instead of the electric shower: −{w} of peak, and a big part of the bill." [ ( "w", wattsText shared (watts "shower") ) ])

                  else
                    Nothing
                , if not model.acInverter && not (List.isEmpty acs) then
                    Just (tr shared "offgrid.tip.acInverter" "❄️ Inverter ACs start gently: no 3× kick, so a smaller inverter is enough.")

                  else
                    Nothing
                , if count "dryer" > 0 && count "shower" > 0 then
                    Just (tr shared "offgrid.tip.dryer" "👕 Never run the dryer during a shower: that alone saves several kW of peak.")

                  else
                    Nothing
                , if count "ev" > 0 then
                    Just (tr shared "offgrid.tip.ev" "🚗 Charge the car in the middle of the day, from the sun, and not while the shower or oven runs.")

                  else
                    Nothing
                , if count "waterheater" > 0 then
                    Just (tr shared "offgrid.tip.boiler" "♨️ Heat water with the sun (solar collector) or on a timer at noon.")

                  else
                    Nothing
                ]
    in
    if List.isEmpty tips then
        text ""

    else
        div [ class "og-tips" ]
            (strong [] [ text (tr shared "offgrid.tip.title" "Power-ups") ] :: List.map (\t -> div [ class "og-tip", testid "og-swap-tip" ] [ text t ]) tips)



-- level 3


{-| Level 3: the outlets' voltage. It decides which inverters and power stations
can be used at all, so it gets a level of its own.
-}
outletsLevel : Shared -> Model -> List (Html Msg)
outletsLevel shared model =
    let
        outlets =
            raw "outlets" model

        outletBtn v title_ sub =
            button [ classList [ ( "og-choice", True ), ( "is-on", outlets == v ) ], onClick (SetOutlets v), testid ("og-outlets-" ++ v) ]
                [ strong [] [ text title_ ], span [ class "og-muted" ] [ text sub ] ]
    in
    [ h3 [] [ text ("⚡ " ++ tr shared "offgrid.outlets.title" "Are your outlets 127 V or 220 V?") ]
    , p [ class "og-warn-inline", testid "og-outlets-why" ] [ text (tr shared "offgrid.outlets.why" "This one is very important: an inverter with the wrong voltage won't run your appliances, or burns them. It decides which inverters and power stations you can use.") ]
    , div [ class "og-choices og-outlets-choices", testid "og-outlets" ]
        [ outletBtn "127" (tr shared "offgrid.outlets.127" "127 V (\"110\")") (tr shared "offgrid.outlets.127sub" "All outlets and the shower are 127 V")
        , outletBtn "220" "220 V" (tr shared "offgrid.outlets.220sub" "All outlets and the shower are 220 V")
        , outletBtn "split" (tr shared "offgrid.outlets.split" "Both: 127 V outlets + 220 V shower/AC") (tr shared "offgrid.outlets.splitSub" "Split phase (bifásico / trifásico)")
        ]
    , p [ class "og-hint", testid "og-outlets-hint" ]
        [ text
            (case outlets of
                "127" ->
                    tr shared "offgrid.outlets.hint127" "127 V inverters (and power stations) only. The 220 V ones are greyed out."

                "220" ->
                    tr shared "offgrid.outlets.hint220" "220 V inverters (and power stations) only. The 127 V ones are greyed out."

                "split" ->
                    tr shared "offgrid.outlets.hintSplit" "Split phase (bifásico 127/220 V) needs an inverter with a 127/220 V output, or two inverters wired in split phase (ask the installer and check the manual). Those are the ones that stay on."

                _ ->
                    tr shared "offgrid.outlets.hintAsk" "It decides which inverters you can use. Not sure? Look at the label on the meter, or ask an electrician; in Brazil it changes from city to city."
            )
        ]
    , h4 [] [ text (tr shared "offgrid.outlets.howTitle" "How to find out") ]
    , ul [ class "og-outlets-how", testid "og-outlets-how" ]
        [ li [] [ text (tr shared "offgrid.outlets.howMeter" "The meter or the bill: \"monofásico\" is usually one voltage only; \"bifásico\" or \"trifásico\" usually means 127 V outlets and 220 V for the shower.") ]
        , li [] [ text (tr shared "offgrid.outlets.howShower" "The shower's label, or the breaker box: a double breaker (two levers tied together) is a 220 V circuit.") ]
        , li [] [ text (tr shared "offgrid.outlets.howAsk" "Still not sure? Ask an electrician before you buy anything.") ]
        ]
    , if model.gridMin == "50" || model.gridMin == "100" then
        p [ class "og-hint", testid "og-outlets-phase-hint" ] [ text (tr shared "offgrid.outlets.phaseHint" "With a two- or three-phase connection (below), it is usually \"Both\".") ]

      else
        text ""
    , connectionView shared model
    ]



-- level 3


sunLevel : Shared -> Model -> List (Html Msg)
sunLevel shared model =
    [ h3 [] [ text ("☀️ " ++ tr shared "offgrid.sun.title" "Where is the house?") ]
    , p [ class "og-hint" ] [ text (tr shared "offgrid.sun.hint" "We look up the real weather of the same months as your bills: how much sun, how many cloudy days.") ]
    , Html.form [ class "og-search", Html.Events.onSubmit SearchCity ]
        [ input [ type_ "search", value model.cityQuery, placeholder (tr shared "offgrid.sun.city" "City"), onInput CityQuery, testid "og-city-search" ] []
        , button [ class "og-btn og-btn-primary", type_ "submit", testid "og-city-go" ] [ text (tr shared "offgrid.sun.search" "Search") ]
        ]
    , case model.geo of
        Loading ->
            p [ class "og-hint" ] [ text "…" ]

        Failed e ->
            p [ class "og-error" ] [ text e ]

        Loaded [] ->
            p [ class "og-error" ] [ text (tr shared "offgrid.sun.none" "No city found with that name.") ]

        Loaded list ->
            if List.length list > 1 then
                ul [ class "og-geo" ]
                    (List.map
                        (\pl ->
                            li [] [ button [ class "og-btn og-btn-ghost", onClick (PickPlace pl), testid "og-city-result" ] [ text (placeName pl) ] ]
                        )
                        list
                    )

            else
                text ""

        Idle ->
            text ""
    , case model.place of
        Just pl ->
            p [ class "og-ok", testid "og-place" ] [ text ("📍 " ++ placeName pl) ]

        Nothing ->
            text ""
    , climateView shared model
    ]


placeName : Place -> String
placeName pl =
    String.join ", " (List.filter (not << String.isEmpty) [ pl.name, pl.admin, pl.country ])


sunIcon : Float -> String
sunIcon s =
    if s >= 5 then
        "☀️"

    else if s >= 3.5 then
        "⛅"

    else
        "🌧️"


climateView : Shared -> Model -> Html Msg
climateView shared model =
    case model.climate of
        Idle ->
            if model.place == Nothing then
                p [ class "og-hint" ] [ text (tr shared "offgrid.sun.average" "Until you choose a city we use an average of 4.5 sun hours a day.") ]

            else
                text ""

        Loading ->
            p [ class "og-scanning" ] [ text (tr shared "offgrid.sun.loading" "Looking up the weather of your months…") ]

        Failed e ->
            p [ class "og-error", testid "og-climate-error" ] [ text e ]

        Loaded c ->
            let
                best =
                    c.months |> List.sortBy .avgSun |> List.reverse |> List.head

                worst =
                    c.months |> List.sortBy .avgSun |> List.head
            in
            div []
                [ div [ class "og-weather-strip", testid "og-weather-strip" ]
                    (List.map
                        (\m ->
                            div [ class "og-weather-month", testid "og-weather-month" ]
                                [ span [ class "og-weather-icon" ] [ text (sunIcon m.avgSun) ]
                                , strong [] [ text (monthLabel shared m.month) ]
                                , span [] [ text (fmtNum shared 1 m.avgSun ++ " h") ]
                                , span [ class "og-muted" ] [ text (trv shared "offgrid.sun.cloudy" "{n} cloudy" [ ( "n", String.fromInt m.cloudyDays ) ]) ]
                                ]
                        )
                        c.months
                    )
                , p [ class "og-hint" ] [ text (tr shared "offgrid.sun.hours" "Hours = peak sun hours a day (kWh of sunlight per m²).") ]
                , case ( best, worst ) of
                    ( Just b, Just w ) ->
                        p [ testid "og-best-worst" ]
                            [ text
                                (trv shared
                                    "offgrid.sun.bestWorst"
                                    "Best month: {best} ({bh} h). Worst month: {worst} ({wh} h)."
                                    [ ( "best", monthLabel shared b.month ), ( "bh", fmtNum shared 1 b.avgSun ), ( "worst", monthLabel shared w.month ), ( "wh", fmtNum shared 1 w.avgSun ) ]
                                )
                            ]

                    _ ->
                        text ""
                , case c.streak |> Maybe.andThen (\st -> if st.days >= 2 then Just st else Nothing) of
                    Just s ->
                        p [ class "og-warn-inline", testid "og-streak" ]
                            [ text (trv shared "offgrid.sun.streak" "Longest cloudy run: {n} days in a row ({from} → {to}). Batteries must get you through days like these." [ ( "n", String.fromInt s.days ), ( "from", s.from ), ( "to", s.to ) ]) ]

                    Nothing ->
                        text ""
                , if List.isEmpty c.unavailable then
                    text ""

                  else
                    p [ class "og-hint" ] [ text (trv shared "offgrid.sun.unavailable" "No weather yet for {months}: they use the average." [ ( "months", String.join ", " (List.map (monthLabel shared) c.unavailable) ) ]) ]
                ]



-- level 4


panelsLevel : Shared -> Model -> Sim.Result -> List (Html Msg)
panelsLevel shared model result =
    let
        cfg =
            simConfig model

        cover =
            Sim.panelsToCover cfg (panelOf model) (validBills model) (weatherDays model)

        used =
            Sim.roofUsed (panelOf model) model.panels

        roof =
            numMaybe "roofArea" model
    in
    [ h3 [] [ text ("🔆 " ++ tr shared "offgrid.panels.title" "Put panels on the roof") ]
    , shopTips shared model [ p [ class "og-muted", testid "og-panels-store-note" ] [ text (tr shared "offgrid.panels.storeNote" "Minha Casa Solar is a store in Minas Gerais: outside MG, check the shipping before you buy. I have no partnership with them, but I buy my equipment there and like their support. Mercado Livre sells all over Brazil.") ] ]
    , topCounter shared 0 "og-panel-top" model.panels Panels (tr shared "offgrid.panels.count" "panels") (Just ( cover, "og-panel-top-suggest" ))
    , div [ class "og-picks", testid "og-panel-picks" ]
        (List.map (panelCard shared model) (cheapestFirst (\_ -> True) panelPerUnit .warrantyYears Catalog.panels)
            ++ [ customCard shared (raw "panelModel" model == "custom") (PickPanel "custom") "og-panel-pick-custom" ]
        )
    , if raw "panelModel" model == "custom" then
        div [ class "og-grid3" ]
            [ field "panelW" (tr shared "offgrid.panels.watts" "Panel (W)") [] (numInput shared model "panelW" "600")
            , field "panelPrice" (trv shared "offgrid.panels.price" "Price each ({cur})" [ ( "cur", model.currency ) ]) [] (numInput shared model "panelPrice" "690")
            , field "panelArea" (tr shared "offgrid.panels.area" "Size (m²)") [] (numInput shared model "panelArea" "2.6")
            ]

      else
        text ""
    , counter shared "og-panel" model.panels Panels (tr shared "offgrid.panels.count" "panels")
    , p [ class "og-hint" ]
        [ text (trv shared "offgrid.panels.coverShort" "{n} panels cover your year." [ ( "n", String.fromInt cover ) ])
        , text " "
        , button [ class "og-link", onClick (Panels cover), testid "og-panel-suggest" ] [ text (trv shared "offgrid.use" "Use {n}" [ ( "n", String.fromInt cover ) ]) ]
        ]
    , field "loss"
        (trv shared "offgrid.panels.lossShort" "Losses: {v}%" [ ( "v", raw "loss" model ) ])
        []
        (input [ type_ "range", HA.min "10", HA.max "30", HA.step "1", value (raw "loss" model), onInput (SetField "loss"), testid "og-loss" ] [])
    , div [ class "og-grid2" ]
        [ field "roofArea" (tr shared "offgrid.panels.roof" "Free roof or ground area (m², optional)") [] (numInput shared model "roofArea" "40")
        , case roof of
            Just r ->
                if used > r then
                    p [ class "og-warn-inline", testid "og-space-warning" ] [ text (trv shared "offgrid.panels.noSpace" "⚠️ {n} panels need about {need} m², more than the {have} m² you have." [ ( "n", String.fromInt model.panels ), ( "need", fmtNum shared 0 used ), ( "have", fmtNum shared 0 r ) ]) ]

                else
                    p [ class "og-ok" ] [ text (trv shared "offgrid.panels.space" "Uses about {need} of {have} m²." [ ( "need", fmtNum shared 0 used ), ( "have", fmtNum shared 0 r ) ]) ]

            Nothing ->
                p [ class "og-hint", testid "og-space-hint" ] [ text (trv shared "offgrid.panels.spaceShort" "{n} panels: about {need} m² in the sun." [ ( "n", String.fromInt model.panels ), ( "need", fmtNum shared 0 used ) ]) ]
        ]
    , Bars.view
        { testid = "og-solar-chart"
        , labels = List.map (.month >> monthLabel shared) result.months
        , series =
            [ { name = tr shared "offgrid.chart.used" "Used", color = "#ef4444", values = List.map .useKwh result.months }
            , { name = tr shared "offgrid.chart.solar" "Solar", color = "#f59e0b", values = List.map .solarKwh result.months }
            , { name = tr shared "offgrid.chart.grid" "From the grid", color = "#3b82f6", values = List.map .gridKwh result.months }
            ]
        , format = \v -> fmtNum shared 0 v
        , height = 230
        }
    , creditSwitch shared model
    ]


creditSwitch : Shared -> Model -> Html Msg
creditSwitch shared model =
    div [ class "og-choices", testid "og-credit" ]
        [ button [ classList [ ( "og-choice", True ), ( "is-on", not model.creditSurplus ) ], onClick (SetCredit False), testid "og-credit-no" ] [ text (tr shared "offgrid.credit.lost" "Extra solar is lost (off-grid / hybrid)") ]
        , button [ classList [ ( "og-choice", True ), ( "is-on", model.creditSurplus ) ], onClick (SetCredit True), testid "og-credit-yes" ] [ text (tr shared "offgrid.credit.yes" "The utility credits extra solar (net metering)") ]
        ]


counter : Shared -> String -> Int -> (Int -> Msg) -> String -> Html Msg
counter shared =
    counterMin shared 0


counterMin : Shared -> Int -> String -> Int -> (Int -> Msg) -> String -> Html Msg
counterMin _ least id_ n toMsg unit =
    div [ class "og-counter", testid (id_ ++ "-counter"), HA.attribute "data-count" (String.fromInt n) ]
        [ button [ class "og-round", onClick (toMsg (n - 1)), disabled (n <= least), testid (id_ ++ "-minus") ] [ text "−" ]
        , strong [ class "og-count" ] [ text (String.fromInt n) ]
        , span [ class "og-count-unit" ] [ text unit ]
        , button [ class "og-round", onClick (toMsg (n + 1)), testid (id_ ++ "-plus") ] [ text "+" ]
        ]



{-| The same − / + as under the catalog, above it too: no scrolling past every
model to change how many. An optional "Use N" with the plan's suggestion.
-}
topCounter : Shared -> Int -> String -> Int -> (Int -> Msg) -> String -> Maybe ( Int, String ) -> Html Msg
topCounter shared least id_ n toMsg unit suggestion =
    div [ class "og-top-count", testid id_ ]
        [ counterMin shared
            least
            id_
            n
            toMsg
            unit
        , case suggestion of
            Just ( k, tid ) ->
                if k /= n && k > 0 then
                    button [ class "og-link", onClick (toMsg k), testid tid ] [ text (trv shared "offgrid.use" "Use {n}" [ ( "n", String.fromInt k ) ]) ]

                else
                    text ""

            Nothing ->
                text ""
        ]


panelCard : Shared -> Model -> Catalog.PanelModel -> Html Msg
panelCard shared model pm =
    let
        on =
            raw "panelModel" model == pm.id
    in
    div [ classList [ ( "og-pick", True ), ( "is-on", on ) ], testid ("og-panel-pick-" ++ pm.id), HA.attribute "data-warranty" (String.fromFloat pm.warrantyYears), HA.attribute "data-rank" (String.fromFloat (Catalog.warrantyRank (panelPerUnit pm) pm.warrantyYears)) ]
        [ button [ class "og-pick-main", onClick (PickPanel pm.id), type_ "button" ]
            [ span [ class "og-pick-watts" ] [ text (fmtNum shared 0 pm.watts ++ " W") ]
            , span [ class "og-pick-name" ] [ text pm.name ]
            , strong [ class "og-pick-price" ] [ text (money shared model pm.price) ]
            , span [ class "og-muted" ] [ text (trv shared "offgrid.pick.perWatt" "{v} per W · PIX" [ ( "v", model.currency ++ " " ++ fmtNum shared 2 (pm.price / pm.watts) ) ]) ]
            , warrantyTag shared pm.warrantyYears pm.perfWarrantyYears
            , bestValueBadge shared (panelValueId == Just pm.id)
            , if pm.preSale then
                span [ class "og-pick-tag" ] [ text (tr shared "offgrid.pick.preSale" "pre-sale") ]

              else
                span [ class "og-pick-tag is-stock" ] [ text (tr shared "offgrid.pick.inStock" "in stock") ]
            ]
        , a [ class "og-pick-link", href (Catalog.mlLink pm.url), HA.target "_blank", HA.rel (linkRel pm.store), testid "og-pick-link" ] [ text (pm.store ++ " ↗") ]
        , alsoAt shared model pm.id
        ]


batteryCard : Shared -> Model -> Catalog.BatteryModel -> Html Msg
batteryCard shared model bm =
    let
        station =
            stationOf model

        fit =
            if station /= Nothing then
                Nothing

            else
                batteryFit model bm

        on =
            raw "batModel" model == bm.id && fit /= Nothing

        invVolts =
            Catalog.inverterById (raw "invModel" model) |> Maybe.map .batteryVolts |> Maybe.withDefault 0
    in
    div
        [ classList [ ( "og-pick", True ), ( "is-on", on ), ( "is-off", fit == Nothing ) ]
        , testid ("og-battery-pick-" ++ bm.id)
        , HA.attribute "data-fits" (if fit == Nothing then "0" else "1")
        , HA.attribute "data-per-unit" (String.fromFloat (bm.price / max 0.1 bm.kwh))
        , HA.attribute "data-bank-price" (String.fromFloat (bankPrice model bm))
        , HA.attribute "data-rank" (String.fromFloat (Catalog.warrantyRank (bankPrice model bm) bm.warrantyYears))
        , HA.attribute "data-known" (if bm.warrantyYears > 0 then "1" else "0")
        , HA.attribute "data-series" (if needsSeries model bm then "1" else "0")
        ]
        [ button [ class "og-pick-main", onClick (PickBattery bm.id), type_ "button", disabled (fit == Nothing) ]
            [ case ( station, fit ) of
                ( Just _, _ ) ->
                    span [ class "og-pick-tag is-off", testid "og-battery-nofit" ] [ text (tr shared "offgrid.batteries.notStation" "does not fit a power station") ]

                ( Nothing, Nothing ) ->
                    span [ class "og-pick-tag is-off", testid "og-battery-nofit" ] [ text (trv shared "offgrid.batteries.notFit" "{bv} V: does not fit your {iv} V inverter" [ ( "bv", String.fromFloat bm.volts ), ( "iv", String.fromFloat invVolts ) ]) ]

                ( Nothing, Just n ) ->
                    if n > 1 then
                        span []
                            [ span [ class "og-pick-tag", testid "og-battery-series" ] [ text (trv shared "offgrid.batteries.series" "{n} in series for {iv} V: {total}" [ ( "n", String.fromInt n ), ( "iv", String.fromFloat invVolts ), ( "total", money shared model (bankPrice model bm) ) ]) ]
                            , if bm.seriesOk then
                                text ""

                              else
                                span [ class "og-muted og-series-note", testid "og-battery-series-note" ] [ text (trv shared "offgrid.batteries.seriesNote" "Prefer a {iv} V battery: in series needs identical batteries and a compatible BMS." [ ( "iv", String.fromFloat invVolts ) ]) ]
                            ]

                    else
                        text ""
            , span [ class "og-pick-watts" ] [ text (fmtNum shared 1 bm.kwh ++ " kWh") ]
            , span [ class "og-pick-name" ] [ text bm.name ]
            , strong [ class "og-pick-price" ] [ text ("~" ++ money shared model bm.price) ]
            , span [ class "og-muted" ] [ text (trv shared "offgrid.pick.range" "seen at {r}" [ ( "r", bm.priceRange ) ]) ]
            , span [ class "og-muted" ] [ text (trv shared "offgrid.pick.perKwh" "{v} per kWh" [ ( "v", money shared model (bm.price / bm.kwh) ) ]) ]
            , warrantyTag shared bm.warrantyYears 0
            , bestValueBadge shared ((batteryOrder model |> List.filter (batteryFits model) |> List.head |> Maybe.map .id) == Just bm.id)
            ]
        , a [ class "og-pick-link", href (Catalog.mlLink bm.url), HA.target "_blank", HA.rel (linkRel bm.store), testid "og-pick-link" ] [ text (bm.store ++ " ↗") ]
        , alsoAt shared model bm.id
        ]


{-| A power station takes only its own maker's packs, a few at most.
-}
stationPacksView : Shared -> Model -> Catalog.PowerStation -> List (Html Msg)
stationPacksView shared model st =
    let
        ( chosen, n ) =
            stationPacksOf model st
    in
    case Catalog.packsFor st.id of
        [] ->
            [ p [ class "og-hint", testid "og-station-no-packs" ] [ text (trv shared "offgrid.packs.none" "The {name} takes no extra batteries: its {kwh} kWh is all it stores." [ ( "name", st.name ), ( "kwh", fmtNum shared 1 st.kwh ) ]) ] ]

        packs ->
            [ h4 [] [ text (trv shared "offgrid.packs.title" "Extra batteries for the {name}" [ ( "name", st.name ) ]) ]
            , div [ class "og-picks", testid "og-pack-picks" ]
                (List.map
                    (\pk ->
                        div [ classList [ ( "og-pick", True ), ( "is-on", Maybe.map .id chosen == Just pk.id ) ], testid ("og-pack-pick-" ++ pk.id) ]
                            [ button [ class "og-pick-main", onClick (PickPack pk.id), type_ "button" ]
                                [ span [ class "og-pick-watts" ] [ text (fmtNum shared 1 pk.kwh ++ " kWh") ]
                                , span [ class "og-pick-name" ] [ text pk.name ]
                                , strong [ class "og-pick-price" ] [ text ("~" ++ money shared model pk.price) ]
                                , span [ class "og-muted" ] [ text (trv shared "offgrid.packs.max" "up to {n} per station" [ ( "n", String.fromInt pk.maxPacks ) ]) ]
                                , warrantyTag shared pk.warrantyYears 0
                                , bestValueBadge shared (List.length packs > 1 && bestValueId (\_ -> True) (\x -> x.price / max 0.1 x.kwh) .warrantyYears .id packs == Just pk.id)
                                ]
                            , a [ class "og-pick-link", href (Catalog.mlLink pk.url), HA.target "_blank", HA.rel (linkRel pk.store), testid "og-pick-link" ] [ text (pk.store ++ " ↗") ]
                            ]
                    )
                    (cheapestFirst (\_ -> True) (\x -> x.price / max 0.1 x.kwh) .warrantyYears packs)
                )
            , case chosen of
                Just pk ->
                    div []
                        [ div [ class "og-counter", testid "og-pack-counter", HA.attribute "data-count" (String.fromInt n) ]
                            [ button [ class "og-round", onClick (Packs (n - 1)), disabled (n <= 0), testid "og-pack-minus" ] [ text "−" ]
                            , strong [ class "og-count" ] [ text (String.fromInt n) ]
                            , span [ class "og-count-unit" ] [ text (tr shared "offgrid.packs.unit" "extra packs") ]
                            , button [ class "og-round", onClick (Packs (n + 1)), disabled (n >= pk.maxPacks), testid "og-pack-plus" ] [ text "+" ]
                            ]
                        , p [ class "og-muted", testid "og-pack-total" ] [ text (trv shared "offgrid.packs.total" "Total stored: {kwh} kWh (max {max} packs)." [ ( "kwh", fmtNum shared 1 (st.kwh + toFloat n * pk.kwh) ), ( "max", String.fromInt pk.maxPacks ) ]) ]
                        ]

                Nothing ->
                    text ""
            ]


{-| Cards that fit first; in each group the best value first: the price per
W / kW / kWh for each year of warranty (`Catalog.warrantyRank`), so a longer
warranty wins at a similar price.
-}
cheapestFirst : (a -> Bool) -> (a -> Float) -> (a -> Float) -> List a -> List a
cheapestFirst fits perUnit years items =
    let
        ( ok, off ) =
            List.partition fits items

        rank x =
            Catalog.rankKey (perUnit x) (years x)
    in
    List.sortBy rank ok ++ List.sortBy rank off


{-| The id of the best value that fits (the first card of `cheapestFirst`):
its card gets the "best value with warranty" badge.
-}
bestValueId : (a -> Bool) -> (a -> Float) -> (a -> Float) -> (a -> String) -> List a -> Maybe String
bestValueId fits perUnit years toId items =
    cheapestFirst fits perUnit years items
        |> List.filter fits
        |> List.head
        |> Maybe.map toId


panelValueId : Maybe String
panelValueId =
    bestValueId (\_ -> True) panelPerUnit .warrantyYears .id Catalog.panels


panelPerUnit : Catalog.PanelModel -> Float
panelPerUnit pm =
    pm.price / max 1 pm.watts


{-| Whether a battery needs others in series to reach the inverter's voltage
(2 × 24 V for 48 V), and its maker does not recommend that setup.
-}
needsSeries : Model -> Catalog.BatteryModel -> Bool
needsSeries model bm =
    Maybe.withDefault 1 (batteryFit model bm) > 1 && not bm.seriesOk


{-| The batteries' preference: one battery at the inverter's own voltage before
several in series, then a stated warranty before none, then the bank's price per
year of warranty.
-}
batteriesByPreference : Model -> List Catalog.BatteryModel -> List Catalog.BatteryModel
batteriesByPreference model =
    List.sortBy
        (\bm ->
            let
                ( unknown, rank ) =
                    Catalog.rankKey (bankPrice model bm) bm.warrantyYears
            in
            ( if needsSeries model bm then 1 else 0, unknown, rank )
        )


{-| The battery cards: the ones that fit, by preference, then the rest. -}
batteryOrder : Model -> List Catalog.BatteryModel
batteryOrder model =
    let
        ( ok, off ) =
            List.partition (batteryFits model) Catalog.batteries
    in
    batteriesByPreference model ok ++ batteriesByPreference model off


batteryFits : Model -> Catalog.BatteryModel -> Bool
batteryFits model bm =
    stationOf model == Nothing && batteryFit model bm /= Nothing


inverterPerUnit : Catalog.InverterModel -> Float
inverterPerUnit im =
    im.price / max 0.1 im.kw


stationPerUnit : Catalog.PowerStation -> Float
stationPerUnit st =
    st.price / max 0.1 st.kwh


{-| A distinct label with the warranty: the longer, the stronger it looks
(10 years or more, 5 to 9, under 5 or not stated). Panels show the product
warranty and the linear power warranty.
-}
warrantyTag : Shared -> Float -> Float -> Html msg
warrantyTag shared years perfYears =
    let
        tier =
            if years >= 10 then
                "is-long"

            else if years >= 5 then
                "is-mid"

            else if years > 0 then
                "is-short"

            else
                "is-unknown"

        num_ y =
            if toFloat (round y) == y then
                String.fromInt (round y)

            else
                fmtNum shared 1 y

        label =
            if years <= 0 then
                tr shared "offgrid.warranty.unknown" "No warranty stated in the listing"

            else if perfYears > 0 && years >= 1 then
                trv shared "offgrid.warranty.panel" "{p} yrs product · {q} yrs power" [ ( "p", num_ years ), ( "q", num_ perfYears ) ]

            else if years < 1 then
                let
                    months =
                        max 1 (round (years * 12))
                in
                if months == 1 then
                    tr shared "offgrid.warranty.month1" "1 month warranty"

                else
                    trv shared "offgrid.warranty.months" "{n} months warranty" [ ( "n", String.fromInt months ) ]

            else if years == 1 then
                tr shared "offgrid.warranty.year1" "1 year warranty"

            else
                trv shared "offgrid.warranty.years" "{n} years warranty" [ ( "n", num_ years ) ]
    in
    span
        [ class ("og-warranty " ++ tier)
        , testid "og-warranty"
        , HA.attribute "data-years" (String.fromFloat years)
        , HA.attribute "data-perf-years" (String.fromFloat perfYears)
        ]
        [ text ("🛡️ " ++ label) ]


bestValueBadge : Shared -> Bool -> Html msg
bestValueBadge shared isBest =
    if isBest then
        span [ class "og-best-value", testid "og-best-value" ] [ text ("⭐ " ++ tr shared "offgrid.warranty.best" "best value with warranty") ]

    else
        text ""


{-| The same item in other stores, dearer or the same price: one link each.
-}
alsoAt : Shared -> Model -> String -> Html Msg
alsoAt shared model id =
    case Catalog.offersFor id of
        [] ->
            text ""

        os ->
            div [ class "og-also", testid "og-also-at" ]
                (span [ class "og-muted" ] [ text (tr shared "offgrid.pick.alsoAt" "also at") ]
                    :: List.map
                        (\o ->
                            a [ class "og-pick-link og-also-link", href (Catalog.mlLink o.url), HA.target "_blank", HA.rel (linkRel o.store), testid "og-also-link" ]
                                [ text (o.store ++ " ↗ " ++ money shared model o.price) ]
                        )
                        os
                )


{-| Mercado Livre links are affiliate links (sponsored); the other stores' are not.
-}
linkRel : String -> String
linkRel store =
    if store == "Mercado Livre" then
        "noopener sponsored"

    else
        "noopener"


customCard : Shared -> Bool -> Msg -> String -> Html Msg
customCard shared on msg id_ =
    div [ classList [ ( "og-pick", True ), ( "is-on", on ) ], testid id_ ]
        [ button [ class "og-pick-main", onClick msg, type_ "button" ]
            [ span [ class "og-pick-watts" ] [ text "✏️" ]
            , span [ class "og-pick-name" ] [ text (tr shared "offgrid.pick.custom" "Another model: type its numbers") ]
            ]
        ]


{-| A one-line hint: its title only; the rest opens on hover, focus or a tap.
-}
infoTip : Model -> { id : String, wrapId : String, title : String, body : List (Html Msg) } -> Html Msg
infoTip model o =
    let
        open =
            model.openTip == o.id
    in
    div [ classList [ ( "og-tip", True ), ( "is-open", open ) ], testid o.wrapId ]
        [ button
            [ class "og-tip-line"
            , type_ "button"
            , onClick (ToggleTip o.id)
            , HA.attribute "aria-expanded" (if open then "true" else "false")
            , HA.attribute "aria-controls" (o.id ++ "-more")
            , testid o.id
            ]
            [ strong [] [ text o.title ]
            , span [ class "og-tip-i", HA.attribute "aria-hidden" "true" ] [ text "ⓘ" ]
            ]
        , div [ class "og-tip-more", HA.id (o.id ++ "-more"), HA.attribute "role" "note", testid (o.id ++ "-more") ] o.body
        ]


{-| The Freira would rather you saved money than bought through the affiliate links.
-}
priceDisclaimer : Shared -> Model -> Html Msg
priceDisclaimer shared model =
    priceTip shared model []


priceTip : Shared -> Model -> List (Html Msg) -> Html Msg
priceTip shared model extra =
    infoTip model
        { id = "og-price-tip"
        , wrapId = "og-price-disclaimer"
        , title = "💸 " ++ tr shared "offgrid.disclaimer.title" "Shop around for the best price!"
        , body =
            [ p [] [ text (tr shared "offgrid.disclaimer.body" "I'd rather you saved your money to have more equipment than bought more expensive equipment to help The Freira :)") ]
            , p [ class "og-muted" ] [ text (trv shared "offgrid.disclaimer.date" "Prices seen on {date} (Minha Casa Solar, Meu Gerador, NeoSolar and Inohouse: PIX price; Mercado Livre listings). They change every week; some links may be affiliate links." [ ( "date", Catalog.pricesDate ) ]) ]
            ]
                ++ extra
        }


{-| Above every catalog: the price, warranty and stores hints, one line each.
`extra` goes in the stores hint (the panels level adds its note about the stores).
-}
shopTips : Shared -> Model -> List (Html Msg) -> Html Msg
shopTips shared model extra =
    div [ class "og-tips-row" ]
        [ priceTip shared model []
        , infoTip model
            { id = "og-warranty-tip"
            , wrapId = "og-warranty-hint"
            , title = "🛡️ " ++ tr shared "offgrid.warranty.tipTitle" "Longer warranty first"
            , body = [ p [] [ text (tr shared "offgrid.warranty.hint" "Longer warranty first: the cards are sorted by the price per W, kW or kWh for each year of warranty (under a year counts as 1 year), the ones that fit first. A warranty not stated in the listing goes to the end. Batteries at your inverter's own voltage come before several in series.") ] ]
            }
        , storesTip shared model extra
        ]


{-| Where to ask for a store or a feature: GitHub issues of the open repo. -}
issuesUrl : String
issuesUrl =
    "https://github.com/mateusfreira/nun-solar-open/issues/new"


{-| A new issue from one of the forms in .github/ISSUE_TEMPLATE ("choose" lists them all). -}
issueTemplate : String -> String
issueTemplate file =
    if file == "" then
        issuesUrl ++ "/choose"

    else
        issuesUrl ++ "?template=" ++ file


storesTip : Shared -> Model -> List (Html Msg) -> Html Msg
storesTip shared model extra =
    infoTip model
        { id = "og-stores-tip"
        , wrapId = "og-stores-hint"
        , title = "🏪 " ++ tr shared "offgrid.stores.tipTitle" "Don't see a store you like? Tell me on GitHub"
        , body =
            extra
                ++ [ p [] [ text (tr shared "offgrid.stores.body" "Found it cheaper somewhere, or know a store you trust? Open an issue on GitHub and I'll check it and add it to the list. Ideas for the planner are welcome too.") ]
                   , div [ class "og-tip-links" ]
                        [ a [ href (issueTemplate "2-loja.yml"), HA.target "_blank", HA.rel "noopener", class "og-tip-link", testid "og-stores-issue-link" ]
                            [ text ("🏪 " ++ tr shared "offgrid.stores.suggest" "Suggest a store") ]
                        , a [ href (issueTemplate "3-ideia.yml"), HA.target "_blank", HA.rel "noopener", class "og-tip-link", testid "og-feature-issue-link" ]
                            [ text ("💡 " ++ tr shared "offgrid.stores.feature" "Ask for a feature") ]
                        ]
                   ]
        }



-- level 4


type alias BudgetOption =
    { key : String, title : String, parts : String, combo : Sim.Combo, use : Msg }


{-| What the budget buys, three ways (inverter + batteries, the 24 V kit, a power
station), and the best of them: the one that goes furthest off-grid. Levels 5
and 9 both answer with it, so they never disagree.
-}
budgetOptions : Shared -> Model -> ( List BudgetOption, Maybe String )
budgetOptions shared model =
    let
        options =
            case numMaybe "budget" model of
                Just b ->
                    optionsBy shared model (Sim.withinBudget b)

                Nothing ->
                    []

        bestKey =
            options |> List.sortBy (\o -> ( -(Sim.effectivePct o.combo), o.combo.cost )) |> List.head |> Maybe.map .key
    in
    ( options, bestKey )


{-| The budget level prices "inverter + batteries" the way its "Use this" button
buys it: the automatic unit count (a split phase: the pair), not a count picked
by hand on the inverter level, and an inverter even when a station is picked.
-}
budgetUsesPlan : Model -> Bool
budgetUsesPlan model =
    stationOf model == Nothing && raw "invUnits" model == ""


{-| When the budget buys nothing yet: the cheapest way that suits the house, and
what it costs. -}
cheapestOption : Shared -> Model -> Maybe BudgetOption
cheapestOption shared model =
    optionsBy shared model (List.sortBy .cost >> List.head)
        |> List.sortBy (\o -> o.combo.cost)
        |> List.head


{-| The three ways (inverter + batteries, the 24 V kit, a power station), each with
the combination `pick` chooses from its list. -}
optionsBy : Shared -> Model -> (List Sim.Combo -> Maybe Sim.Combo) -> List BudgetOption
optionsBy shared model pick =
    let
        planCombos =
            if budgetUsesPlan model then
                model.combos

            else
                model.invCombos

        planInv =
            Catalog.inverterById (raw "invModel" model)

        invName c =
            case c.inverter of
                Just i ->
                    i.name

                Nothing ->
                    Maybe.map .name planInv |> Maybe.withDefault "?"
    in
    List.filterMap identity
        [ pick planCombos
            |> Maybe.map
                (\c ->
                    { key = "plan"
                    , title = "🔌 " ++ tr shared "offgrid.budget.plan" "Inverter + batteries (installer)"
                    , parts = trv shared "offgrid.budget.planParts" "{inv} + {b} × {bat} + {p} panels" [ ( "inv", invLabel shared model (invName c) ), ( "b", String.fromInt c.batteries ), ( "bat", Maybe.map .name (Catalog.batteryById (raw "batModel" model)) |> Maybe.withDefault (fmtNum shared 1 (num "batKwh" model) ++ " kWh") ), ( "p", String.fromInt c.panels ) ]
                    , combo = c
                    , use = UsePlan c.panels c.batteries
                    }
                )
        , Maybe.map2 Tuple.pair (smallKitFor model) (pick model.kitCombos)
            |> Maybe.map
                (\( ( im, bm ), c ) ->
                    { key = "kit"
                    , title = "🔋 " ++ tr shared "offgrid.small.kit" "24 V kit (installer)"
                    , parts = trv shared "offgrid.budget.planParts" "{inv} + {b} × {bat} + {p} panels" [ ( "inv", im.name ), ( "b", String.fromInt c.batteries ), ( "bat", bm.name ), ( "p", String.fromInt c.panels ) ]
                    , combo = c
                    , use = UseKit im.id bm.id c.panels c.batteries
                    }
                )
        , model.stationCombos
            |> List.filterMap (\( st, cs ) -> pick cs |> Maybe.map (Tuple.pair st))
            |> List.sortBy (\( _, c ) -> ( -(Sim.effectivePct c), c.cost ))
            |> List.head
            |> Maybe.map
                (\( st, c ) ->
                    { key = "station"
                    , title = "🔋 " ++ tr shared "offgrid.small.station" "Power station (plug & play)"
                    , parts = trv shared "offgrid.budget.stationParts" "{name} + {p} panels" [ ( "name", st.name ), ( "p", String.fromInt c.panels ) ]
                    , combo = c
                    , use = UseStation st.id c.panels
                    }
                )
        ]


bestBudgetOption : Shared -> Model -> Maybe BudgetOption
bestBudgetOption shared model =
    let
        ( options, bestKey ) =
            budgetOptions shared model
    in
    List.filter (\o -> Just o.key == bestKey) options |> List.head


{-| Level 4: what the budget buys, three ways (inverter + batteries, the 24 V
kit, a power station), with the best one marked; picking one goes on to the
panels, inverter and batteries to customize it.
-}
budgetLevel : Shared -> Model -> List (Html Msg)
budgetLevel shared model =
    let
        budget =
            numMaybe "budget" model

        ( options, bestKey ) =
            budgetOptions shared model
    in
    [ h3 [] [ text ("💰 " ++ tr shared "offgrid.budget.title" "Your budget") ]
    , p [ class "og-hint" ] [ text (tr shared "offgrid.budget.hint" "Say what you can spend: we show what it buys, three ways. Pick one, then change the panels, inverter and batteries on the next levels.") ]
    , div [ class "og-grid3" ]
        [ field "budget" (trv shared "offgrid.journey.budget" "Your budget ({cur})" [ ( "cur", model.currency ) ]) [] (numBox shared model { key = "budget", ph = fmtNum shared 0 30000, tid = "og-budget" })
        ]
    , p [ class "og-hint", testid "og-budget-outlets" ]
        [ text (trv shared "offgrid.budget.outlets" "Your outlets: {o}. Only what suits them is shown." [ ( "o", outletsText (raw "outlets" model) ) ])
        , text " "
        , button [ class "og-link", onClick (GoLevel 3), testid "og-budget-outlets-change" ] [ text (tr shared "offgrid.budget.outletsChange" "Change") ]
        ]
    , case budget of
        Nothing ->
            p [ class "og-hint", testid "og-budget-empty" ] [ text (tr shared "offgrid.journey.noBudget" "Type a budget to see where it gets you.") ]

        Just b ->
            if List.isEmpty options then
                div [ class "og-too-small-box", testid "og-too-small" ]
                    (p [ class "og-hint" ] [ text (trv shared "offgrid.journey.tooSmall" "{budget} does not buy a first panel, battery and inverter yet." [ ( "budget", money shared model b ) ]) ]
                        :: (case cheapestOption shared model of
                                Just o ->
                                    let
                                        needed =
                                            toFloat (ceiling (o.combo.cost / 500) * 500)
                                    in
                                    [ p [ class "og-hint", testid "og-cheapest-hint" ]
                                        [ text (trv shared "offgrid.budget.cheapest" "The cheapest that suits your house costs {cost}: {more} more." [ ( "cost", money shared model o.combo.cost ), ( "more", money shared model (o.combo.cost - b) ) ]) ]
                                    , div [ class "og-small-grid" ] [ budgetCard shared model Nothing o ]
                                    , button [ class "og-btn og-btn-sm", onClick (SetField "budget" (String.fromFloat needed)), testid "og-budget-raise" ]
                                        [ text (trv shared "offgrid.budget.raise" "Make my budget {cost}" [ ( "cost", money shared model needed ) ]) ]
                                    ]

                                Nothing ->
                                    []
                           )
                    )

            else
                div [ class "og-small-grid", testid "og-budget-options" ]
                    (List.map (budgetCard shared model bestKey) options)
    ]


budgetCard : Shared -> Model -> Maybe String -> BudgetOption -> Html Msg
budgetCard shared model bestKey o =
    div [ classList [ ( "og-small-card", True ), ( "is-best", Just o.key == bestKey ) ], testid ("og-budget-option-" ++ o.key), HA.attribute "data-best" (if Just o.key == bestKey then "1" else "0"), HA.attribute "data-pct" (fmtNum shared 0 (Sim.effectivePct o.combo)) ]
        [ if Just o.key == bestKey then
            span [ class "og-pick-tag is-stock", testid "og-budget-best" ] [ text ("⭐ " ++ tr shared "offgrid.budget.best" "best for your budget") ]

          else
            text ""
        , strong [] [ text o.title ]
        , p [ testid "og-budget-parts" ] [ text o.parts ]
        , p [ class "og-small-numbers" ]
            [ strong [ testid "og-budget-cost", HA.attribute "data-cost" (String.fromFloat o.combo.cost) ] [ text (money shared model o.combo.cost) ]
            , text " · "
            , strong [] [ text (trv shared "offgrid.small.pct" "{pct}% off-grid" [ ( "pct", fmtNum shared 0 (Sim.effectivePct o.combo) ) ]) ]
            ]
        , span [ class "og-muted" ] [ text (trv shared "offgrid.budget.saves" "saves about {save} a year" [ ( "save", money shared model o.combo.savingsPerYear ) ]) ]
        , button [ class "og-btn og-btn-primary og-btn-sm", onClick o.use, testid ("og-budget-use-" ++ o.key) ] [ text (tr shared "offgrid.budget.use" "Use this and customize") ]
        ]



-- level 5


batteriesLevel : Shared -> Model -> Sim.Result -> List (Html Msg)
batteriesLevel shared model result =
    let
        cfg =
            simConfig model

        sizes =
            Sim.batteriesFor cfg (batteryOf model) (validBills model)

        peak =
            peakOf model

        powerOk =
            Sim.batteryPowerOk peak (batteryOf model) model.batteries
    in
    [ h3 [] [ text ("🔋 " ++ tr shared "offgrid.batteries.title" "Store the sun for the night") ]
    , case stationOf model of
        Just st ->
            div []
                (p [ class "og-warn-inline", testid "og-battery-station-hint" ] [ text (trv shared "offgrid.batteries.station" "You picked a power station ({name}) on level 7: its battery is inside. Only its own extra packs fit it." [ ( "name", st.name ) ]) ]
                    :: stationPacksView shared model st
                )

        Nothing ->
            case Catalog.inverterById (raw "invModel" model) of
                Just im ->
                    p [ class "og-hint", testid "og-battery-fit-hint" ] [ text (trv shared "offgrid.batteries.fitHint" "Batteries for your {name} ({v} V battery bank). The ones that do not fit are greyed out." [ ( "name", im.name ), ( "v", String.fromFloat im.batteryVolts ) ]) ]

                Nothing ->
                    text ""
    , shopTips shared model []
    , if stationOf model /= Nothing then
        text ""

      else
        topCounter shared 0 "og-battery-top" model.batteries Batteries (tr shared "offgrid.batteries.count" "batteries") (Just ( sizes.night, "og-battery-top-suggest" ))
    , div [ class "og-picks", testid "og-battery-picks" ]
        (List.map (batteryCard shared model) (batteryOrder model)
            ++ (if stationOf model == Nothing then
                    [ customCard shared (raw "batModel" model == "custom") (PickBattery "custom") "og-battery-pick-custom" ]

                else
                    []
               )
        )
    , if stationOf model /= Nothing then
        text ""

      else if raw "batModel" model == "custom" then
        div [ class "og-grid4" ]
            [ field "batKwh" (tr shared "offgrid.batteries.kwh" "Battery (kWh)") [] (numInput shared model "batKwh" "4.8")
            , field "batUsable" (tr shared "offgrid.batteries.usable" "Usable %") [] (numInput shared model "batUsable" "90")
            , field "batKw" (tr shared "offgrid.batteries.kw" "Max power (kW)") [] (numInput shared model "batKw" "2.4")
            , field "batPrice" (trv shared "offgrid.panels.price" "Price each ({cur})" [ ( "cur", model.currency ) ]) [] (numInput shared model "batPrice" "6400")
            ]

      else
        text ""
    , if stationOf model /= Nothing then
        text ""

      else
        counter shared "og-battery" model.batteries Batteries (tr shared "offgrid.batteries.count" "batteries")
    , if stationOf model /= Nothing then
        text ""

      else
        p [ class "og-hint" ]
        [ text (trv shared "offgrid.batteries.night" "One night: {n}." [ ( "n", String.fromInt sizes.night ) ])
        , text " "
        , button [ class "og-link", onClick (Batteries sizes.night), testid "og-battery-night" ] [ text (trv shared "offgrid.use" "Use {n}" [ ( "n", String.fromInt sizes.night ) ]) ]
        , text " · "
        , text (trv shared "offgrid.batteries.days3" "Three days without sun (if you have no grid and no generator): {n}." [ ( "n", String.fromInt sizes.days3 ) ])
        , text " "
        , button [ class "og-link", onClick (Batteries sizes.days3), testid "og-battery-days3" ] [ text (trv shared "offgrid.use" "Use {n}" [ ( "n", String.fromInt sizes.days3 ) ]) ]
        ]
    , field "dayShare"
        (trv shared "offgrid.batteries.dayShare" "How much do you use while the sun is up? {v}%" [ ( "v", raw "dayShare" model ) ])
        []
        (input [ type_ "range", HA.min "10", HA.max "90", HA.step "5", value (raw "dayShare" model), onInput (SetField "dayShare"), testid "og-day-share" ] [])
    , if stationOf model == Nothing && model.batteries > 0 && not powerOk then
        p [ class "og-warn-inline", testid "og-power-warning" ]
            [ text (trv shared "offgrid.batteries.power" "⚠️ {n} batteries deliver {have}, your peak is {need}: add batteries for power, not just for energy." [ ( "n", String.fromInt model.batteries ), ( "have", wattsText shared (toFloat model.batteries * num "batKw" model * 1000) ), ( "need", wattsText shared peak.watts ) ]) ]

      else
        text ""
    , p [ testid "og-grid-free-days" ]
        [ text (trv shared "offgrid.batteries.free" "{n} of {d} days with no grid at all." [ ( "n", String.fromInt result.gridFreeDays ), ( "d", String.fromInt result.days ) ]) ]
    , Bars.view
        { testid = "og-battery-chart"
        , labels = List.map (.month >> monthLabel shared) result.months
        , series =
            [ { name = tr shared "offgrid.chart.before" "Bill today", color = "#ef4444", values = List.map .billBefore result.months }
            , { name = tr shared "offgrid.chart.after" "Bill with solar", color = "#22c55e", values = List.map .billAfter result.months }
            ]
        , format = money shared model
        , height = 220
        }
    ]



-- level 6


-- level 6


{-| Level 6: an inverter with batteries (an installer puts them in), or a power
station (plug & play: battery, inverter and solar charger in one box).
-}
inverterLevel : Shared -> Model -> List (Html Msg)
inverterLevel shared model =
    let
        station =
            raw "sysKind" model == "station"
    in
    div [ class "og-sys-kind", testid "og-sys-kind" ]
        [ span [ class "og-field-label" ] [ text (tr shared "offgrid.sys.question" "What kind of system?") ]
        , div [ class "og-choices" ]
            [ button [ classList [ ( "og-choice", True ), ( "is-on", not station ) ], onClick (SetSysKind "inverter"), testid "og-sys-inverter" ]
                [ strong [] [ text ("🔌 " ++ tr shared "offgrid.sys.inverter" "Inverter + batteries") ]
                , span [ class "og-muted" ] [ text (tr shared "offgrid.sys.inverterSub" "an installer puts them in; grows with the house") ]
                ]
            , button [ classList [ ( "og-choice", True ), ( "is-on", station ) ], onClick (SetSysKind "station"), testid "og-sys-station" ]
                [ strong [] [ text ("🔋 " ++ tr shared "offgrid.sys.station" "Power station (plug & play)") ]
                , span [ class "og-muted" ] [ text (tr shared "offgrid.sys.stationSub" "all in one box; no installer, no technical know-how") ]
                ]
            ]
        ]
        :: (if station then
                stationLevel shared model

            else
                inverterPicks shared model
           )


stationLevel : Shared -> Model -> List (Html Msg)
stationLevel shared model =
    let
        peak =
            peakOf model
    in
    [ h3 [] [ text ("🔋 " ++ tr shared "offgrid.station.title" "Choose a power station") ]
    , p [ class "og-hint" ] [ text (tr shared "offgrid.station.hint" "A power station is a battery, an inverter and a solar charger in one box. Plug the panels into it and your things into it: no installer needed.") ]
    , p [ class "og-station-note", testid "og-station-note" ] [ text ("ℹ️ " ++ tr shared "offgrid.station.note" "The Freira has hands-on experience only with EcoFlow (it runs at home). Bluetti is a well-known alternative.") ]
    , shopTips shared model []
    , div [ class "og-picks", testid "og-station-picks" ] (List.map (stationCard shared model) (cheapestFirst (\st -> acFits model st.ac) stationPerUnit .warrantyYears Catalog.powerStations))
    , case stationOf model of
        Just st ->
            let
                cap =
                    stationCap model st

                pw =
                    num "panelW" model
            in
            div [ class "og-units-box", testid "og-station-plan" ]
                [ p [ testid "og-station-summary" ]
                    [ text
                        (trv shared
                            "offgrid.station.summary"
                            "{name}: {kwh} kWh of battery, {ac} out, panels up to {solar} ({n} × {pw}). No inverter or batteries to buy: they are inside."
                            [ ( "name", st.name ), ( "kwh", fmtNum shared 2 st.kwh ), ( "ac", wattsText shared st.acW ), ( "solar", wattsText shared st.solarW ), ( "n", String.fromInt cap ), ( "pw", wattsText shared pw ) ]
                        )
                    ]
                , if model.panels > cap then
                    p [ class "og-warn-inline", testid "og-station-panels-warning" ]
                        [ text (trv shared "offgrid.station.panels" "⚠️ It takes up to {solar} of panels: only {n} of your {p} panels count." [ ( "solar", wattsText shared st.solarW ), ( "n", String.fromInt cap ), ( "p", String.fromInt model.panels ) ])
                        , text " "
                        , button [ class "og-link", onClick (Panels cap), testid "og-station-panels-fit" ] [ text (trv shared "offgrid.use" "Use {n}" [ ( "n", String.fromInt cap ) ]) ]
                        ]

                  else
                    text ""
                , if peak.watts > st.acW then
                    p [ class "og-warn-inline", testid "og-station-peak-warning" ]
                        [ text (trv shared "offgrid.station.peak" "⚠️ Your house's peak is {peak}; it gives {ac}. It runs what you plug into it — lights, fridge, TV, internet — not the electric shower or the whole house." [ ( "peak", wattsText shared peak.watts ), ( "ac", wattsText shared st.acW ) ]) ]

                  else
                    text ""
                , p [ class "og-hint", testid "og-station-wiring" ] [ text (tr shared "offgrid.station.wiring" "🔌 To power the house wiring (not just the things plugged into it) you need an electrician to add a transfer switch.") ]
                ]

        Nothing ->
            text ""
    ]


{-| On a card that does not suit the outlets (level 7): why it is grey.
-}
outletTag : Shared -> Model -> String -> Html Msg
outletTag shared model ac =
    if acFits model ac then
        text ""

    else
        span [ class "og-pick-tag is-off", testid "og-outlets-nofit" ] [ text (trv shared "offgrid.outlets.notFit" "{ac} out: your outlets are {o}" [ ( "ac", ac ), ( "o", outletsText (raw "outlets" model) ) ]) ]


stationCard : Shared -> Model -> Catalog.PowerStation -> Html Msg
stationCard shared model st =
    let
        on =
            stationOf model |> Maybe.map (\x -> x.id == st.id) |> Maybe.withDefault False
    in
    div [ classList [ ( "og-pick", True ), ( "is-on", on ), ( "is-off", not (acFits model st.ac) ) ], testid ("og-station-pick-" ++ st.id), HA.attribute "data-brand" st.brand, HA.attribute "data-fits" (if acFits model st.ac then "1" else "0"), HA.attribute "data-rank" (String.fromFloat (Catalog.warrantyRank (stationPerUnit st) st.warrantyYears)) ]
        [ button [ class "og-pick-main", onClick (PickStation st.id), type_ "button", disabled (not (acFits model st.ac)) ]
            [ outletTag shared model st.ac
            , span [ class "og-pick-watts" ] [ text (fmtNum shared 2 st.kwh ++ " kWh") ]
            , span [ class "og-pick-name" ] [ text st.name ]
            , strong [ class "og-pick-price" ] [ text ("~" ++ money shared model st.price) ]
            , span [ class "og-muted" ] [ text (trv shared "offgrid.station.specs" "{ac} out · {solar} of panels · {v}" [ ( "ac", wattsText shared st.acW ), ( "solar", wattsText shared st.solarW ), ( "v", st.ac ) ]) ]
            , if st.note == "expandable" then
                span [ class "og-muted" ] [ text (tr shared "offgrid.station.expandable" "takes extra batteries later") ]

              else
                text ""
            , warrantyTag shared st.warrantyYears 0
            , bestValueBadge shared (bestValueId (\x -> acFits model x.ac) stationPerUnit .warrantyYears .id Catalog.powerStations == Just st.id)
            , span [ classList [ ( "og-pick-tag", True ), ( "is-stock", st.brand == "EcoFlow" ) ] ]
                [ text
                    (if st.brand == "EcoFlow" then
                        tr shared "offgrid.station.creatorUses" "The Freira uses EcoFlow"

                     else
                        tr shared "offgrid.station.plugPlay" "plug & play"
                    )
                ]
            ]
        , a [ class "og-pick-link", href (Catalog.mlLink st.url), HA.target "_blank", HA.rel (linkRel st.store), testid "og-pick-link" ] [ text (st.store ++ " ↗") ]
        , alsoAt shared model st.id
        ]


inverterPicks : Shared -> Model -> List (Html Msg)
inverterPicks shared model =
    let
        peak =
            peakOf model

        chosen =
            baseInverter model

        cat =
            Catalog.inverterById (raw "invModel" model)

        setup =
            { panels = model.panels, batteries = model.batteries }

        arrayW =
            arrayWatts model

        units label_ n i =
            div [ class "og-units", testid label_, HA.attribute "data-units" (String.fromInt n) ]
                [ strong [ class "og-units-n" ] [ text (String.fromInt n ++ " ×") ]
                , div []
                    [ strong [] [ text i.name ]
                    , span [ class "og-muted" ] [ text (money shared model (toFloat n * i.price) ++ " · " ++ fmtKw (toFloat n * i.kw) ++ " kW, " ++ fmtKw (toFloat n * i.surgeKw) ++ " kW " ++ tr shared "offgrid.inverter.forSeconds" "for a few seconds") ]
                    ]
                ]
    in
    [ h3 [] [ text ("🔌 " ++ tr shared "offgrid.inverter.choose" "Choose the inverter") ]
    , p [ class "og-hint" ] [ text (tr shared "offgrid.inverter.hint" "The inverter turns the panels' and batteries' DC into the house's AC. Several units can work in parallel: two smaller ones often cost less than one big one.") ]
    , shopTips shared model []
    , case chosen of
        Just _ ->
            topCounter shared (minUnits model) "og-inverter-top" (inverterUnits model) InverterUnits (tr shared "offgrid.inverter.units" "units") Nothing

        Nothing ->
            text ""
    , div [ class "og-picks", testid "og-inverter-picks" ]
        (List.map (inverterCard shared model) (cheapestFirst (invFits model) inverterPerUnit .warrantyYears Catalog.inverters)
            ++ [ customCard shared (cat == Nothing) (PickInverter "custom") "og-inverter-pick-custom" ]
        )
    , if cat == Nothing then
        div [ class "og-grid3" ]
            [ field "inv0Kw" (tr shared "offgrid.inverter.kw" "Power (kW)") [] (numInput shared model "inv0Kw" "5")
            , field "inv0Surge" (tr shared "offgrid.inverter.surge" "Surge (kW)") [] (numInput shared model "inv0Surge" "10")
            , field "inv0Price" (trv shared "offgrid.panels.price" "Price each ({cur})" [ ( "cur", model.currency ) ]) [] (numInput shared model "inv0Price" "3300")
            ]

      else
        text ""
    , case chosen of
        Just i ->
            let
                nPeak =
                    unitsFor i peak.watts peak.surgeWatts

                nArray =
                    unitsFor i (arrayW / 1.25) 0
            in
            div [ class "og-units-box" ]
                [ p [] [ text (trv shared "offgrid.inverter.peakNeed" "To run the whole house off the grid (peak {peak}, {surge} when a motor starts):" [ ( "peak", wattsText shared peak.watts ), ( "surge", wattsText shared peak.surgeWatts ) ]) ]
                , units "og-inverter-units-peak" nPeak i
                , if model.keepGrid then
                    div []
                        [ p [] [ text (trv shared "offgrid.inverter.arrayNeed" "Keeping the grid, for your {p} panels and {b} batteries (the grid covers the rest of the peak):" [ ( "p", String.fromInt setup.panels ), ( "b", String.fromInt setup.batteries ) ]) ]
                        , units "og-inverter-units-array" nArray i
                        ]

                  else
                    text ""
                , case cat of
                    Just c ->
                        div []
                            [ if nPeak > c.parallelMax && c.parallelMax <= 1 then
                                p [ class "og-warn-inline", testid "og-inverter-parallel-warning" ] [ text (trv shared "offgrid.inverter.noParallelNeed" "⚠️ This model does not work in parallel, and the peak needs {n} units. Pick a bigger model, one that supports parallel, or lower the peak (level 2)." [ ( "n", String.fromInt nPeak ) ]) ]

                              else if nPeak > c.parallelMax then
                                p [ class "og-warn-inline", testid "og-inverter-parallel-warning" ] [ text (trv shared "offgrid.inverter.tooMany" "⚠️ This model goes up to {max} in parallel; you would need {n}. Pick a bigger model or lower the peak (level 2)." [ ( "max", String.fromInt c.parallelMax ), ( "n", String.fromInt nPeak ) ]) ]

                              else
                                text ""
                            , if model.creditSurplus && c.kind == "offgrid" then
                                p [ class "og-warn-inline", testid "og-inverter-credit-warning" ] [ text (tr shared "offgrid.inverter.noExport" "⚠️ This is an off-grid inverter: it does not feed the grid, so no net-metering credits. For credits pick a hybrid (Deye) or a grid-tie inverter.") ]

                              else
                                text ""
                            , p [ class "og-muted" ] [ text (trv shared "offgrid.inverter.ac" "Output {ac} · battery {bv} V · up to {max} in parallel." [ ( "ac", c.ac ), ( "bv", String.fromFloat c.batteryVolts ), ( "max", String.fromInt c.parallelMax ) ]) ]
                            ]

                    Nothing ->
                        text ""
                ]

        Nothing ->
            p [ class "og-warn-inline" ] [ text (tr shared "offgrid.inverter.empty" "Type the inverter's power to size it.") ]
    , case chosen of
        Just i ->
            inverterCount shared model i cat

        Nothing ->
            text ""
    , swapTips shared model
    ]


{-| How many inverters to buy: − / + (0 = "I already have one"), with the
warnings right away when the model cannot take that many in parallel or the
units fall short of what the plan needs.
-}
inverterCount : Shared -> Model -> Sim.Inverter -> Maybe Catalog.InverterModel -> Html Msg
inverterCount shared model i cat =
    let
        n =
            inverterUnits model

        need =
            suggestedUnits model

        manual =
            manualUnits model /= Nothing

        parallelMax =
            Maybe.map .parallelMax cat
    in
    div [ class "og-units-box og-inv-count", testid "og-inverter-plan" ]
        [ div [ class "og-inv-count-row" ]
            [ strong [] [ text (tr shared "offgrid.inverter.buy" "Inverters you will buy") ]
            , counterMin shared (minUnits model) "og-inverter" n InverterUnits (tr shared "offgrid.inverter.units" "units")
            , if manual then
                button [ class "og-btn og-btn-ghost og-btn-sm", onClick InverterAuto, testid "og-inverter-auto" ]
                    [ text (trv shared "offgrid.inverter.auto" "Use the suggestion ({n})" [ ( "n", String.fromInt need ) ]) ]

              else
                span [ class "og-muted", testid "og-inverter-auto-on" ] [ text (tr shared "offgrid.inverter.autoOn" "suggested by the plan") ]
            ]
        , p [ class "og-muted", testid "og-inverter-total" ]
            [ text
                (trv shared
                    "offgrid.inverter.total"
                    "{n} × {name}: {kw} kW, {cost}"
                    [ ( "n", String.fromInt n )
                    , ( "name", i.name )
                    , ( "kw", fmtKw (toFloat n * i.kw) )
                    , ( "cost"
                      , if invOwned model then
                            tr shared "offgrid.inverter.ownedCost" "already yours (not in the cost)"

                        else
                            money shared model (toFloat n * i.price)
                      )
                    ]
                )
            ]
        , label [ class "og-check", testid "og-inverter-owned" ]
            [ input [ type_ "checkbox", HA.checked (invOwned model), Html.Events.onCheck SetInvOwned, testid "og-inverter-owned-box" ] []
            , text (" " ++ tr shared "offgrid.inverter.owned" "I already have this inverter (leave it out of the cost)")
            ]
        , case parallelMax of
            Just pm ->
                if n > 1 && pm <= 1 then
                    p [ class "og-warn-inline", testid "og-inverter-count-parallel-warning" ]
                        [ text (trv shared "offgrid.inverter.noParallel" "⛔ {name} does not work in parallel: only 1 unit can be used. For more power, pick a model that supports parallel." [ ( "name", i.name ) ]) ]

                else if n > pm then
                    p [ class "og-warn-inline", testid "og-inverter-count-parallel-warning" ]
                        [ text (trv shared "offgrid.inverter.overMax" "⛔ {name} goes up to {max} in parallel: {n} will not work together." [ ( "name", i.name ), ( "max", String.fromInt pm ), ( "n", String.fromInt n ) ]) ]

                else
                    text ""

            Nothing ->
                text ""
        , if n > 0 && n < need then
            p [ class "og-warn-inline", testid "og-inverter-count-short-warning" ]
                [ text (trv shared "offgrid.inverter.short" "⚠️ {n} × {kw} kW is less than the plan needs ({need} units)." [ ( "n", String.fromInt n ), ( "kw", fmtKw i.kw ), ( "need", String.fromInt need ) ]) ]

          else
            text ""
        ]


inverterCard : Shared -> Model -> Catalog.InverterModel -> Html Msg
inverterCard shared model im =
    let
        on =
            raw "invModel" model == im.id

        link =
            if im.store == "Mercado Livre" then
                Catalog.mlLink im.url

            else
                im.url
    in
    div [ classList [ ( "og-pick", True ), ( "is-on", on ), ( "is-off", not (invFits model im) ) ], testid ("og-inverter-pick-" ++ im.id), HA.attribute "data-fits" (if invFits model im then "1" else "0"), HA.attribute "data-split" (if pairsSplit model im then String.fromInt im.splitMin else "0"), HA.attribute "data-per-unit" (String.fromFloat (im.price / max 0.1 im.kw)), HA.attribute "data-rank" (String.fromFloat (Catalog.warrantyRank (inverterPerUnit im) im.warrantyYears)), HA.attribute "data-known" (if im.warrantyYears > 0 then "1" else "0") ]
        [ button [ class "og-pick-main", onClick (PickInverter im.id), type_ "button", disabled (not (invFits model im)) ]
            [ outletTag shared model im.ac
            , if im.id == "felicity-5048" then
                span [ class "og-pick-tag is-stock og-freira", testid "og-freira-uses" ] [ text ("🏠 " ++ tr shared "offgrid.inverter.freiraUses" "The Freira uses 2 of these in parallel at home") ]

              else
                text ""
            , span [ class "og-pick-watts" ] [ text (fmtKw im.kw ++ " kW") ]
            , span [ class "og-pick-name" ] [ text im.name ]
            , strong [ class "og-pick-price" ] [ text ("~" ++ money shared model im.price) ]
            , span [ class "og-muted" ] [ text (trv shared "offgrid.pick.range" "seen at {r}" [ ( "r", im.priceRange ) ]) ]
            , span [ class "og-muted" ] [ text (trv shared "offgrid.pick.perKw" "{v} per kW" [ ( "v", money shared model (im.price / max 0.1 im.kw) ) ]) ]
            , span [ class "og-muted" ] [ text (im.ac ++ " · " ++ trv shared "offgrid.inverter.parallel" "up to {n} in parallel" [ ( "n", String.fromInt im.parallelMax ) ]) ]
            , warrantyTag shared im.warrantyYears 0
            , bestValueBadge shared (bestValueId (invFits model) inverterPerUnit .warrantyYears .id Catalog.inverters == Just im.id)
            , if pairsSplit model im then
                span [ class "og-pick-tag is-split", testid "og-inverter-split-note" ] [ text ("⚡ " ++ trv shared "offgrid.inverter.splitPair" "127/220 V with {n} or more in split phase" [ ( "n", String.fromInt im.splitMin ) ]) ]

              else
                text ""
            , span
                [ classList [ ( "og-pick-tag", True ), ( "is-stock", im.kind == "hybrid" ) ] ]
                [ text
                    (if im.kind == "hybrid" then
                        tr shared "offgrid.inverter.hybrid" "hybrid · net metering"

                     else
                        tr shared "offgrid.inverter.offgrid" "off-grid"
                    )
                ]
            ]
        , a [ class "og-pick-link", href link, HA.target "_blank", HA.rel (linkRel im.store), testid "og-pick-link" ] [ text (im.store ++ " ↗") ]
        , alsoAt shared model im.id
        ]


journeyLevel : Shared -> Model -> Sim.Result -> List (Html Msg)
journeyLevel shared model result =
    let
        peak =
            peakOf model

        inv =
            Sim.pickInverter peak (inverters model)

        steps =
            Sim.journey [ 25, 50, 75, 90, 100 ] model.combos

        budget =
            numMaybe "budget" model

        affordable =
            budget |> Maybe.andThen (\b -> Sim.withinBudget b model.combos)

        nowSetup =
            planSetup model

        station =
            stationOf model

        nowCost =
            planCost model

        best =
            bestBudgetOption shared model

        stepText c =
            case station of
                Just st ->
                    trv shared "offgrid.journey.stepStation" "Panels: {p} · Power station: {name} · {cost}" [ ( "p", String.fromInt c.panels ), ( "name", st.name ), ( "cost", money shared model c.cost ) ]

                Nothing ->
                    trv shared "offgrid.journey.step" "Panels: {p} · Batteries: {b} · Inverter: {inv} · {cost}" [ ( "p", String.fromInt c.panels ), ( "b", String.fromInt c.batteries ), ( "inv", Maybe.map (.name >> invLabel shared model) c.inverter |> Maybe.withDefault "?" ), ( "cost", money shared model c.cost ) ]

        sizes =
            Sim.batteriesFor (simConfig model) (batteryOf model) (validBills model)

        payback c =
            if c.savingsPerYear > 0 then
                trv shared "offgrid.journey.payback" "pays back in {y} years" [ ( "y", fmtNum shared 1 (c.cost / c.savingsPerYear) ) ]

            else
                "—"

        monthsN =
            max 1 (List.length result.months)

        -- the best step: the one that pays back soonest
        paybackYears c =
            if c.savingsPerYear > 0 then
                Just (c.cost / c.savingsPerYear)

            else
                Nothing

        bestTarget =
            steps
                |> List.filterMap (\st -> st.combo |> Maybe.andThen paybackYears |> Maybe.map (\y -> ( y, st.target )))
                |> List.sortBy Tuple.first
                |> List.head
                |> Maybe.map Tuple.second
    in
    [ h3 [] [ text ("🗺️ " ++ tr shared "offgrid.journey.title" "Your journey to off-grid") ]
    , priceDisclaimer shared model
    , div [ class "og-grid3" ]
        [ field "budget" (trv shared "offgrid.journey.budget" "Your budget ({cur})" [ ( "cur", model.currency ) ]) [] (numBox shared model { key = "budget", ph = fmtNum shared 0 30000, tid = "og-budget" })
        , field "extras"
            (trv shared "offgrid.journey.extrasPct" "Installation & extras: {v}%" [ ( "v", fmtNum shared 0 (num "extras" model) ) ])
            []
            (div [ class "og-num" ]
                [ input [ type_ "range", HA.min "0", HA.max "50", HA.step "5", value (fmtNum shared 0 (num "extras" model)), onInput (SetField "extras"), testid "og-input-extras" ] []
                , span [ class "og-hint", testid "og-extras-hint" ] [ text (tr shared "offgrid.journey.extrasHint" "Cables, breakers, the panel mounts and the labour. Doing it yourself: about 10%; with an installer: 20–30%.") ]
                ]
            )
        , div [ class "og-field-wrap" ]
            [ p [ class "og-hint" ]
                [ text
                    (case station of
                        Just st ->
                            trv shared "offgrid.journey.nowStation" "Your current pick ({name}, panels: {p}) costs {c}." [ ( "name", st.name ), ( "p", String.fromInt nowSetup.panels ), ( "c", money shared model nowCost ) ]

                        Nothing ->
                            trv shared "offgrid.journey.now" "Your current pick (panels: {p}, batteries: {b}) costs {c}." [ ( "p", String.fromInt model.panels ), ( "b", String.fromInt model.batteries ), ( "c", money shared model nowCost ) ]
                    )
                ]
            , overBudget shared model
            ]
        ]
    , keepGridView shared model
    , creditSwitch shared model
    , div [ class "og-journey" ]
        (List.map
            (\s ->
                let
                    here =
                        case ( affordable, s.combo ) of
                            ( Just a, Just c ) ->
                                Sim.effectivePct a >= min s.target 99.5 && c.cost <= a.cost

                            _ ->
                                False
                in
                div
                    [ classList [ ( "og-journey-step", True ), ( "is-reached", here ), ( "is-best", bestTarget == Just s.target ) ]
                    , testid "og-journey-step"
                    , HA.attribute "data-pct" (String.fromFloat s.target)
                    , HA.attribute "data-best" (if bestTarget == Just s.target then "1" else "0")
                    , HA.attribute "data-payback" (s.combo |> Maybe.andThen paybackYears |> Maybe.map String.fromFloat |> Maybe.withDefault "")
                    ]
                    [ div [ class "og-journey-dot" ] [ text (String.fromFloat s.target ++ "%") ]
                    , case s.combo of
                        Just c ->
                            div [ class "og-journey-body" ]
                                [ if bestTarget == Just s.target then
                                    span [ class "og-pick-tag is-stock og-journey-best", testid "og-journey-best" ] [ text ("⭐ " ++ tr shared "offgrid.journey.best" "best: pays back soonest") ]

                                  else
                                    text ""
                                , strong [] [ text (stepText c) ]
                                , span []
                                    [ text
                                        (trv shared
                                            "offgrid.journey.saves"
                                            "Bill about {bill}/month · saves {save}/year · {payback}"
                                            [ ( "bill", money shared model (c.billAfter / toFloat monthsN) ), ( "save", money shared model c.savingsPerYear ), ( "payback", payback c ) ]
                                        )
                                    ]
                                , button [ class "og-link", onClick (Setup c.panels c.batteries), testid "og-journey-pick" ] [ text (tr shared "offgrid.journey.try" "Put it on the house") ]
                                ]

                        Nothing ->
                            div [ class "og-journey-body" ]
                                [ span [ class "og-muted" ]
                                    [ text
                                        (if station /= Nothing then
                                            tr shared "offgrid.journey.outStation" "Not reachable with this power station; try a bigger one, or inverter + batteries."

                                         else
                                            tr shared "offgrid.journey.out" "Not reachable with these panels and batteries; try bigger ones."
                                        )
                                    ]
                                ]
                    ]
            )
            steps
        )
    , case ( budget, best ) of
        ( Just b, Just o ) ->
            div [ class "og-here", testid "og-you-are-here", HA.attribute "data-key" o.key, HA.attribute "data-pct" (fmtNum shared 0 (Sim.effectivePct o.combo)) ]
                [ strong [] [ text (trv shared "offgrid.journey.here" "📍 With {budget} you get to {pct}% off-grid" [ ( "budget", money shared model b ), ( "pct", fmtNum shared 0 (Sim.effectivePct o.combo) ) ]) ]
                , p [] [ text (trv shared "offgrid.journey.bestWay" "The best way for your budget: {title}. {parts} ({cost}); saves about {save} a year." [ ( "title", o.title ), ( "parts", o.parts ), ( "cost", money shared model o.combo.cost ), ( "save", money shared model o.combo.savingsPerYear ) ]) ]
                , button [ class "og-btn og-btn-primary og-btn-sm", onClick o.use, testid "og-here-use" ] [ text (tr shared "offgrid.journey.useBest" "Put it on the house") ]
                , case ( o.key, affordable ) of
                    ( "plan", _ ) ->
                        text ""

                    ( _, Just a ) ->
                        p [ class "og-muted", testid "og-here-path" ]
                            [ text (trv shared "offgrid.journey.pathPlan" "On the milestones below (inverter + batteries) the same money gets to {pct}% ({cost})." [ ( "pct", fmtNum shared 0 (Sim.effectivePct a) ), ( "cost", money shared model a.cost ) ]) ]

                    _ ->
                        text ""
                ]

        ( Just b, Nothing ) ->
            case affordable of
                Just a ->
                    div [ class "og-here", testid "og-you-are-here" ]
                        [ strong [] [ text (trv shared "offgrid.journey.here" "📍 With {budget} you get to {pct}% off-grid" [ ( "budget", money shared model b ), ( "pct", fmtNum shared 0 (Sim.effectivePct a) ) ]) ]
                        , p []
                            [ text
                                (case station of
                                    Just st ->
                                        trv shared "offgrid.journey.buyStation" "Buy {name} and {p} panels ({cost}); save about {save} a year." [ ( "name", st.name ), ( "p", String.fromInt a.panels ), ( "cost", money shared model a.cost ), ( "save", money shared model a.savingsPerYear ) ]

                                    Nothing ->
                                        trv shared "offgrid.journey.buy" "Buy {p} panels and {b} batteries ({cost}); save about {save} a year." [ ( "p", String.fromInt a.panels ), ( "b", String.fromInt a.batteries ), ( "cost", money shared model a.cost ), ( "save", money shared model a.savingsPerYear ) ]
                                )
                            ]
                        ]

                Nothing ->
                    p [ class "og-hint", testid "og-too-small" ] [ text (trv shared "offgrid.journey.tooSmall" "{budget} does not buy a first panel, battery and inverter yet." [ ( "budget", money shared model b ) ]) ]

        _ ->
            p [ class "og-hint" ] [ text (tr shared "offgrid.journey.noBudget" "Type a budget to see where it gets you.") ]
    , startSmall shared model budget steps monthsN payback
    , div [ class "og-full", testid "og-full-meaning" ]
        [ strong [ class "og-full-title" ] [ text ("💡 " ++ tr shared "offgrid.journey.fullTitle" "What does 100% off-grid mean?") ]
        , p [] [ text (tr shared "offgrid.journey.fullHow" "The sun and the batteries cover all the electricity on your bills (99.5% or more), worked out day by day with the losses already taken off. The batteries must also handle the house's peak.") ]
        , p [ class "og-full-backup", testid "og-full-backup" ] [ strong [] [ text ("🔌 " ++ tr shared "offgrid.journey.fullBackup" "With the grid as a backup you don't need to reach 100%: every step saves money.") ] ]
        , p [ testid "og-full-days3" ] [ text ("🌾 " ++ trv shared "offgrid.journey.days3" "No grid and no generator, on a farm for example? Then have at least 3 days of battery ({n} batteries for your use). This is separate advice: it does not change the percentages." [ ( "n", String.fromInt sizes.days3 ) ]) ]
        ]
    , shoppingList shared model result
    ]


{-| Is there anything on the house to buy?
-}
hasPlan : Model -> Bool
hasPlan model =
    stationOf model /= Nothing || model.panels + model.batteries > 0


type alias ShopItem =
    { kind : String, name : String, qty : Int, unit : Float, url : String, store : String, warranty : Maybe ( Float, Float ) }


{-| The plan on the house as a list to buy: each item, how many, the price, the
store; installation and extras on top. Its total is `planCost`.
-}
shopItems : Shared -> Model -> List ShopItem
shopItems shared model =
    let
        setup =
            planSetup model

        panel =
            panelOf model

        panelItem =
            case Catalog.panelById (raw "panelModel" model) of
                Just pm ->
                    { kind = "panel", name = pm.name, qty = setup.panels, unit = panel.price, url = pm.url, store = pm.store, warranty = Just ( pm.warrantyYears, pm.perfWarrantyYears ) }

                Nothing ->
                    { kind = "panel", name = trv shared "offgrid.shop.panel" "{w} panel" [ ( "w", wattsText shared panel.watts ) ], qty = setup.panels, unit = panel.price, url = "", store = "", warranty = Nothing }

        rest =
            case stationOf model of
                Just st ->
                    let
                        ( pack, n ) =
                            stationPacksOf model st
                    in
                    { kind = "station", name = st.name, qty = 1, unit = st.price, url = st.url, store = st.store, warranty = Just ( st.warrantyYears, 0 ) }
                        :: (case pack of
                                Just pk ->
                                    [ { kind = "pack", name = pk.name, qty = n, unit = pk.price, url = pk.url, store = pk.store, warranty = Just ( pk.warrantyYears, 0 ) } ]

                                Nothing ->
                                    []
                           )

                Nothing ->
                    let
                        invItem =
                            case ( planInverter model, Catalog.inverterById (raw "invModel" model) ) of
                                ( Just i, Just im ) ->
                                    if i.price > 0 && im.price > 0 then
                                        [ { kind = "inverter", name = im.name, qty = max 1 (round (i.price / im.price)), unit = im.price, url = im.url, store = im.store, warranty = Just ( im.warrantyYears, 0 ) } ]

                                    else
                                        []

                                ( Just i, Nothing ) ->
                                    if i.price > 0 then
                                        [ { kind = "inverter", name = i.name, qty = 1, unit = i.price, url = "", store = "", warranty = Nothing } ]

                                    else
                                        []

                                _ ->
                                    []

                        bat =
                            batteryOf model

                        batItem =
                            case Catalog.batteryById (raw "batModel" model) of
                                Just bm ->
                                    { kind = "battery", name = bm.name, qty = model.batteries, unit = bat.price, url = bm.url, store = bm.store, warranty = Just ( bm.warrantyYears, 0 ) }

                                Nothing ->
                                    { kind = "battery", name = trv shared "offgrid.shop.battery" "{kwh} kWh battery" [ ( "kwh", fmtNum shared 1 bat.kwh ) ], qty = model.batteries, unit = bat.price, url = "", store = "", warranty = Nothing }
                    in
                    invItem ++ [ batItem ]
    in
    if hasPlan model then
        (panelItem :: rest) |> List.filter (\it -> it.qty > 0)

    else
        []


{-| A plan with an inverter and batteries always says what happens to the
inverter: bought (a line of the list), already owned (0 units on level 7), or
missing (none chosen). Never left out without a word.
-}
type InverterGap
    = InverterListed
    | InverterOwned String
    | InverterMissing


inverterGap : Model -> List ShopItem -> InverterGap
inverterGap model items =
    if stationOf model /= Nothing || List.any (\it -> it.kind == "inverter") items || List.isEmpty items then
        InverterListed

    else
        case ( manualUnits model, baseInverter model ) of
            ( Just 0, Just i ) ->
                InverterOwned i.name

            ( _, Just i ) ->
                -- an inverter at no price: the one already at home
                InverterOwned i.name

            ( _, Nothing ) ->
                InverterMissing


{-| The end of the game: the plan as a shopping list, to copy, print or send to
an installer.
-}
shoppingList : Shared -> Model -> Sim.Result -> Html Msg
shoppingList shared model result =
    let
        items =
            shopItems shared model

        gap =
            inverterGap model items

        gapText =
            case gap of
                InverterOwned name ->
                    Just (trv shared "offgrid.shop.invOwned" "Inverter: {name}, the one you already have (not in the cost)" [ ( "name", name ) ])

                InverterMissing ->
                    Just ("⚠️ " ++ tr shared "offgrid.shop.invMissing" "No inverter yet: pick one on step 3.2 Inverter")

                InverterListed ->
                    Nothing

        subtotal =
            List.sum (List.map (\it -> toFloat it.qty * it.unit) items)

        extrasPct =
            num "extras" model

        extras =
            subtotal * extrasPct / 100

        total =
            subtotal + extras

        monthsN =
            max 1 (List.length result.months)

        payback =
            if result.savingsPerYear > 0 then
                trv shared "offgrid.journey.payback" "pays back in {y} years" [ ( "y", fmtNum shared 1 (total / result.savingsPerYear) ) ]

            else
                ""

        summary =
            trv shared
                "offgrid.shop.summary"
                "{pct}% off the grid · bill about {bill}/month · saves {save}/year · {payback}"
                [ ( "pct", fmtNum shared 0 result.offGridPct ), ( "bill", money shared model (result.billAfter / toFloat monthsN) ), ( "save", money shared model result.savingsPerYear ), ( "payback", payback ) ]

        lineText it =
            String.fromInt it.qty
                ++ " × "
                ++ it.name
                ++ ": "
                ++ money shared model (toFloat it.qty * it.unit)
                ++ (if it.url /= "" then
                        " (" ++ it.store ++ ": " ++ it.url ++ ")"

                    else
                        ""
                   )

        listText =
            String.join "\n"
                ([ tr shared "offgrid.shop.title" "My solar shopping list" ++ " (NunSolar)" ]
                    ++ List.map (\it -> "- " ++ lineText it) items
                    ++ (gapText |> Maybe.map (\g -> [ "- " ++ g ]) |> Maybe.withDefault [])
                    ++ [ "- " ++ trv shared "offgrid.shop.extras" "Installation & extras ({pct}%)" [ ( "pct", fmtNum shared 0 extrasPct ) ] ++ ": " ++ money shared model extras
                       , tr shared "offgrid.shop.total" "Total" ++ ": " ++ money shared model total
                       , summary
                       , tr shared "offgrid.shop.estimate" "Estimates, not a quote: check with an installer."
                       ]
                )
    in
    if List.isEmpty items then
        div [ class "og-shop is-empty", testid "og-shop" ]
            [ strong [] [ text ("🛒 " ++ tr shared "offgrid.shop.title" "My solar shopping list") ]
            , p [ class "og-hint" ] [ text (tr shared "offgrid.shop.empty" "Put panels and batteries on the house (a milestone above, or the levels before) and your shopping list appears here.") ]
            ]

    else
        div [ class "og-shop", testid "og-shop" ]
            [ if gap == InverterMissing then
                text ""

              else
                div [ class "og-shop-ready", testid "og-plan-ready" ]
                    [ span [ class "og-shop-flag" ] [ text "🎉" ]
                    , div []
                        [ strong [] [ text (tr shared "offgrid.shop.ready" "Your plan is ready!") ]
                        , p [ class "og-muted" ] [ text (tr shared "offgrid.shop.readyHint" "Take this list to an installer, or shop around: prices change every week.") ]
                        ]
                    ]
            , h4 [] [ text ("🛒 " ++ tr shared "offgrid.shop.title" "My solar shopping list") ]
            , div [ class "og-shop-table" ]
                (List.map
                    (\it ->
                        div [ class "og-shop-row", testid "og-shop-item" ]
                            [ span [ class "og-shop-qty" ] [ text (String.fromInt it.qty ++ " ×") ]
                            , span [ class "og-shop-name" ]
                                [ text it.name
                                , if it.url /= "" then
                                    a [ href it.url, HA.target "_blank", HA.rel (linkRel it.store), class "og-shop-link", testid "og-shop-link" ] [ text (it.store ++ " ↗") ]

                                  else
                                    text ""
                                , case it.warranty of
                                    Just ( y, perf ) ->
                                        warrantyTag shared y perf

                                    Nothing ->
                                        text ""
                                ]
                            , span [ class "og-shop-unit og-muted" ] [ text (money shared model it.unit) ]
                            , strong [ class "og-shop-sub" ] [ text (money shared model (toFloat it.qty * it.unit)) ]
                            ]
                    )
                    items
                    ++ (case gap of
                            InverterOwned name ->
                                [ div [ class "og-shop-row is-owned", testid "og-shop-inverter-owned" ]
                                    [ span [ class "og-shop-qty" ] [ text "✓" ]
                                    , span [ class "og-shop-name" ]
                                        [ text (trv shared "offgrid.shop.invOwned" "Inverter: {name}, the one you already have (not in the cost)" [ ( "name", name ) ])
                                        , text " "
                                        , button [ class "og-link", onClick (GoLevel 7), testid "og-shop-inverter-change" ] [ text (tr shared "offgrid.shop.invChange" "Change") ]
                                        ]
                                    , span [] []
                                    , strong [ class "og-shop-sub og-muted" ] [ text (money shared model 0) ]
                                    ]
                                ]

                            InverterMissing ->
                                [ div [ class "og-shop-row is-missing", testid "og-shop-inverter-missing" ]
                                    [ span [ class "og-shop-qty" ] [ text "⚠️" ]
                                    , span [ class "og-shop-name" ]
                                        [ text (tr shared "offgrid.shop.invMissing" "No inverter yet: pick one on step 3.2 Inverter")
                                        , text " "
                                        , button [ class "og-btn og-btn-primary og-btn-sm", onClick (GoLevel 7), testid "og-shop-inverter-pick" ] [ text (tr shared "offgrid.shop.invPick" "Pick the inverter") ]
                                        ]
                                    , span [] []
                                    , span [] []
                                    ]
                                ]

                            InverterListed ->
                                []
                       )
                    ++ [ div [ class "og-shop-row is-extra", testid "og-shop-extras" ]
                            [ span [ class "og-shop-qty" ] []
                            , span [ class "og-shop-name" ] [ text (trv shared "offgrid.shop.extras" "Installation & extras ({pct}%)" [ ( "pct", fmtNum shared 0 extrasPct ) ]) ]
                            , span [] []
                            , strong [ class "og-shop-sub" ] [ text (money shared model extras) ]
                            ]
                       , div [ class "og-shop-row is-total", testid "og-shop-total", HA.attribute "data-total" (String.fromInt (round total)) ]
                            [ span [ class "og-shop-qty" ] []
                            , strong [ class "og-shop-name" ] [ text (tr shared "offgrid.shop.total" "Total") ]
                            , span [] []
                            , strong [ class "og-shop-sub" ] [ text (money shared model total) ]
                            ]
                       ]
                )
            , p [ class "og-shop-summary", testid "og-shop-summary" ] [ text summary ]
            , div [ class "og-shop-actions" ]
                [ button [ class "og-btn og-btn-primary", onClick (CopyList listText), testid "og-shop-copy" ]
                    [ text
                        (if model.copied then
                            "✓ " ++ tr shared "offgrid.shop.copied" "Copied"

                         else
                            "📋 " ++ tr shared "offgrid.shop.copy" "Copy the list"
                        )
                    ]
                , button [ class "og-btn", onClick PrintList, testid "og-shop-print" ] [ text ("🖨️ " ++ tr shared "offgrid.shop.print" "Print / PDF") ]
                , a [ class "og-btn", href ("https://wa.me/?text=" ++ Url.percentEncode listText), HA.target "_blank", HA.rel "noopener", testid "og-shop-whatsapp" ] [ text ("💬 " ++ tr shared "offgrid.shop.whatsapp" "Send by WhatsApp") ]
                ]
            ]


{-| Cheaper ways in, next to the journey: a 24 V kit (the cheapest 24 V
inverter and battery, with the panels that do the most within the budget) and
the cheapest power station the budget buys. When the budget does not reach the
first milestone they are the way to start; otherwise an alternative.
-}
startSmall : Shared -> Model -> Maybe Float -> List Sim.Step -> Int -> (Sim.Combo -> String) -> Html Msg
startSmall shared model budget steps monthsN payback =
    let
        first =
            steps |> List.head |> Maybe.andThen .combo

        short =
            case ( budget, first ) of
                ( Just b, Just c ) ->
                    b < c.cost

                ( Just _, Nothing ) ->
                    True

                _ ->
                    False

        -- within the budget, or (none is) the cheapest, marked as over it
        pick cs =
            case Sim.bestWithin budget cs of
                Just c ->
                    Just ( c, False )

                Nothing ->
                    cs |> List.sortBy .cost |> List.head |> Maybe.map (\c -> ( c, True ))

        kit =
            Maybe.map2 Tuple.pair (smallKitFor model) (pick model.kitCombos)

        byPrice =
            List.sortBy (Tuple.first >> (\st -> Catalog.rankKey st.price st.warrantyYears)) model.stationCombos

        station =
            case
                byPrice
                    |> List.filterMap (\( st, cs ) -> Sim.bestWithin budget cs |> Maybe.map (\c -> ( st, ( c, False ) )))
                    |> List.head
            of
                Just found ->
                    Just found

                Nothing ->
                    byPrice |> List.head |> Maybe.andThen (\( st, cs ) -> pick cs |> Maybe.map (Tuple.pair st))

        numbers c over =
            [ p [ class "og-small-numbers" ]
                [ strong [ testid "og-small-cost" ] [ text (money shared model c.cost) ]
                , text " · "
                , strong [] [ text (trv shared "offgrid.small.pct" "{pct}% off-grid" [ ( "pct", fmtNum shared 0 (Sim.effectivePct c) ) ]) ]
                , if over then
                    span [ class "og-pick-tag", testid "og-small-over" ] [ text (tr shared "offgrid.small.over" "over your budget") ]

                  else
                    text ""
                ]
            , span [ class "og-muted" ]
                [ text
                    (trv shared
                        "offgrid.journey.saves"
                        "Bill about {bill}/month · saves {save}/year · {payback}"
                        [ ( "bill", money shared model (c.billAfter / toFloat monthsN) ), ( "save", money shared model c.savingsPerYear ), ( "payback", payback c ) ]
                    )
                ]
            ]
    in
    div [ classList [ ( "og-small", True ), ( "is-short", short ) ], testid "og-start-small", HA.attribute "data-short" (if short then "1" else "0") ]
        [ strong [ class "og-small-title" ]
            [ text
                (if short then
                    "🌱 " ++ tr shared "offgrid.small.title" "Start small"

                 else
                    "🔀 " ++ tr shared "offgrid.small.otherTitle" "Other ways to spend the same"
                )
            ]
        , p [ class "og-hint" ]
            [ text
                (if short then
                    tr shared "offgrid.small.short" "Your budget does not reach the first step yet. Two cheaper ways to start:"

                 else
                    tr shared "offgrid.small.alt" "The same budget with fewer parts:"
                )
            ]
        , div [ class "og-small-grid" ]
            [ case kit of
                Just ( ( im, bm ), ( c, over ) ) ->
                    div [ class "og-small-card", testid "og-small-kit" ]
                        [ strong [] [ text ("🔌 " ++ tr shared "offgrid.small.kit" "24 V kit (installer)") ]
                        , p []
                            [ text
                                (trv shared
                                    "offgrid.small.kitParts"
                                    "{inv} + {b} × {bat} + {p} × {pw} panel"
                                    [ ( "inv", im.name ), ( "b", String.fromInt c.batteries ), ( "bat", bm.name ), ( "p", String.fromInt c.panels ), ( "pw", wattsText shared (num "panelW" model) ) ]
                                )
                            ]
                        , div [] (numbers c over)
                        , p [ class "og-muted" ] [ text (trv shared "offgrid.small.kitHint" "Cheaper parts at 24 V. Runs up to {kw} kW at once; with the grid kept, the grid covers the rest." [ ( "kw", fmtNum shared 1 im.kw ) ]) ]
                        , button [ class "og-btn og-btn-primary og-btn-sm", onClick (UseKit im.id bm.id c.panels c.batteries), testid "og-small-kit-use" ] [ text (tr shared "offgrid.small.useKit" "Use this kit") ]
                        ]

                Nothing ->
                    text ""
            , case station of
                Just ( st, ( c, over ) ) ->
                    div [ class "og-small-card", testid "og-small-station", HA.attribute "data-station" st.id ]
                        [ strong [] [ text ("🔋 " ++ tr shared "offgrid.small.station" "Power station (plug & play)") ]
                        , p [] [ text (trv shared "offgrid.small.stationParts" "{name} ({kwh} kWh) + {p} × {pw} panel" [ ( "name", st.name ), ( "kwh", fmtNum shared 2 st.kwh ), ( "p", String.fromInt c.panels ), ( "pw", wattsText shared (num "panelW" model) ) ]) ]
                        , div [] (numbers c over)
                        , p [ class "og-muted" ] [ text (trv shared "offgrid.small.stationHint" "No installer: plug the panels and your things into it. Up to {ac} — the fridge, lights, TV, internet; not the shower." [ ( "ac", wattsText shared st.acW ) ]) ]
                        , button [ class "og-btn og-btn-primary og-btn-sm", onClick (UseStation st.id c.panels), testid "og-small-station-use" ] [ text (tr shared "offgrid.small.useStation" "Use this station") ]
                        ]

                Nothing ->
                    text ""
            ]
        ]


warnings : Shared -> Html Msg
warnings shared =
    div [ class "og-warning", testid "og-warning" ]
        [ strong [] [ text ("⚠️ " ++ tr shared "offgrid.warn.title" "Before you buy") ]
        , ul []
            (List.map (\t -> li [] [ text t ])
                [ tr shared "offgrid.warn.vary" "Your use changes month to month, and so does the weather: no year is like another."
                , tr shared "offgrid.warn.loss" "There are always losses: dirt, heat, cables, the inverter."
                , tr shared "offgrid.warn.more" "Plan for more than you need."
                , tr shared "offgrid.warn.days3" "With no grid and no generator (a farm, for example), keep at least 3 days of battery."
                , tr shared "offgrid.warn.grid" "With the grid as a backup you don't need to be 100% off-grid."
                , tr shared "offgrid.warn.estimate" "These are estimates, not a quote: ask an installer before buying."
                ]
            )
        ]



-- LEFT SIDE: THE HOUSE, THE METER, THE BADGES


scene : Shared -> Model -> Sim.Result -> Html Msg
scene shared model result =
    let
        monthsN =
            max 1 (List.length result.months)

        sunAvg =
            case loadedClimate model of
                Just c ->
                    if List.isEmpty c.days then
                        Sim.defaultSunKwhM2

                    else
                        (List.map .sunKwhM2 c.days |> List.sum) / toFloat (List.length c.days)

                Nothing ->
                    Sim.defaultSunKwhM2

        billNow =
            if model.panels + model.batteries > 0 then
                result.billAfter / toFloat monthsN

            else
                result.billBefore / toFloat monthsN

        icons =
            model.appliances
                |> List.filter (\a -> a.count > 0)
                |> List.filterMap (\a -> catalogFor a.kind |> Maybe.map .icon)
                |> List.take 8

        pct =
            if result.useKwh <= 0 then
                0

            else
                result.offGridPct
    in
    div [ class "og-scene", testid "og-scene" ]
        [ Keyed.node "div"
            [ class "og-scene-stage" ]
            [ ( "house3d"
              , Html.node "og-house-3d"
                    [ HA.attribute "panels" (String.fromInt model.panels)
                    , HA.attribute "batteries"
                        (if stationOf model /= Nothing then
                            "0"

                         else
                            String.fromInt model.batteries
                        )
                    , HA.attribute "inverters" (String.fromInt (inverterUnits model))
                    , HA.attribute "station"
                        (if stationOf model /= Nothing then
                            "1"

                         else
                            "0"
                        )
                    , HA.attribute "sun" (String.fromFloat (toFloat (round (clamp 0.2 1 (sunAvg / 6) * 100)) / 100))
                    , HA.attribute "grid"
                        (if model.keepGrid then
                            "true"

                         else
                            "false"
                        )
                    , HA.attribute "pct" (String.fromInt (round pct))
                    , HA.attribute "level" (String.fromInt model.level)
                    , testid "og-house-3d"
                    ]
                    []
              )
            , ( "svg"
              , svg [ A.viewBox "0 0 560 380", A.class "og-scene-svg" ]
                    ([ Scene.defs
                     , rect [ A.x "0", A.y "0", A.width "560", A.height "380", A.fill "url(#og-sky)", A.class "og-sky" ] []
                     , rect [ A.x "0", A.y "318", A.width "560", A.height "62", A.class "og-ground" ] []
                     , if model.level >= 4 || model.place /= Nothing then
                        Scene.sun 485 64 (clamp 0.2 1 (sunAvg / 6))

                       else
                        g [] []
                     , gridPole model
                     , Scene.house 130 108 (if List.isEmpty model.bills then 0 else 600)
                     ]
                        ++ roofPanels model.panels
                        ++ (if stationOf model /= Nothing then
                                stationBox

                            else
                                batteryStack model.batteries
                           )
                    )
              )
            ]
        , div [ class "og-bill-tag", testid "og-house-bill" ]
            [ span [ class "og-tag-label" ] [ text (tr shared "offgrid.scene.bill" "Bill per month") ]
            , strong [ class "og-tag-value" ] [ text (if List.isEmpty model.bills then "—" else money shared model billNow) ]
            ]
        , if List.isEmpty icons then
            text ""

          else
            div [ class "og-icons" ] [ text (String.join " " icons) ]
        ]


gridPole : Model -> Svg.Svg msg
gridPole model =
    g
        [ A.class
            (if model.keepGrid then
                "og-pole"

             else
                "og-pole is-off"
            )
        ]
        [ rect [ A.x "50", A.y "150", A.width "8", A.height "170", A.rx "2" ] []
        , rect [ A.x "34", A.y "156", A.width "40", A.height "6", A.rx "2" ] []
        , Svg.path [ A.d "M74 160 Q 120 175 170 205", A.class "og-wire" ] []
        , if model.keepGrid then
            g [] []

          else
            text_ [ A.x "40", A.y "140", A.class "og-pole-x" ] [ Svg.text "✕" ]
        ]


{-| Panels in rows along the roof (house drawn at 130,108; roof from x 10 to 270,
eave at y 92, ridge at y 0). What does not fit goes on the ground.
-}
roofPanels : Int -> List (Svg.Svg msg)
roofPanels n =
    let
        slots =
            List.range 0 4
                |> List.concatMap
                    (\r ->
                        let
                            y =
                                78 - toFloat r * 15

                            inset =
                                (92 - y) * 130 / 92 + 8

                            x0 =
                                10 + inset

                            x1 =
                                270 - inset

                            count =
                                floor ((x1 - x0 + 3) / 23)
                        in
                        List.range 0 (count - 1) |> List.map (\c -> ( x0 + toFloat c * 23, y ))
                    )

        shown =
            List.take n slots

        extra =
            n - List.length shown
    in
    List.indexedMap
        (\k ( x, y ) ->
            rect
                [ A.x (String.fromFloat (130 + x))
                , A.y (String.fromFloat (108 + y))
                , A.width "20"
                , A.height "12"
                , A.rx "1.5"
                , A.fill "url(#ef-panel)"
                , A.class "og-roof-panel"
                , HA.style "animation-delay" (String.fromInt (modBy 6 k * 40) ++ "ms")
                ]
                []
        )
        shown
        ++ (if extra > 0 then
                [ text_ [ A.x "260", A.y "336", A.class "og-extra" ] [ Svg.text ("+" ++ String.fromInt extra ++ " ☀︎") ] ]

            else
                []
           )


{-| The drawn house's power station: a grey box with a screen by the wall.
-}
stationBox : List (Svg.Svg msg)
stationBox =
    [ g [ A.class "og-station" ]
        [ rect [ A.x "446", A.y "276", A.width "56", A.height "42", A.rx "7" ] []
        , rect [ A.x "454", A.y "284", A.width "22", A.height "12", A.rx "2", A.class "og-station-screen" ] []
        ]
    ]


batteryStack : Int -> List (Svg.Svg msg)
batteryStack n =
    let
        shown =
            min n 12
    in
    List.map
        (\k ->
            let
                col =
                    modBy 3 k

                row =
                    k // 3
            in
            g [ A.class "og-battery" ]
                [ rect [ A.x (String.fromInt (440 + col * 36)), A.y (String.fromInt (296 - row * 26)), A.width "32", A.height "22", A.rx "4" ] []
                , rect [ A.x (String.fromInt (444 + col * 36)), A.y (String.fromInt (302 - row * 26)), A.width "18", A.height "10", A.rx "2", A.class "og-battery-level" ] []
                ]
        )
        (List.range 0 (shown - 1))
        ++ (if n > shown then
                [ text_ [ A.x "440", A.y "190", A.class "og-extra" ] [ Svg.text ("+" ++ String.fromInt (n - shown) ++ " 🔋") ] ]

            else
                []
           )


meter : Shared -> Model -> Sim.Result -> Html Msg
meter shared model result =
    let
        pct =
            if result.useKwh <= 0 then
                0

            else
                result.offGridPct
    in
    div [ class "og-meter", testid "og-meter", HA.attribute "data-pct" (String.fromInt (round pct)) ]
        [ div [ class "og-meter-head" ]
            [ span [] [ text (tr shared "offgrid.meter" "Off-grid") ]
            , strong [ testid "og-meter-value" ] [ text (String.fromInt (round pct) ++ "%") ]
            ]
        , div [ class "og-meter-bar" ]
            (div [ class "og-meter-fill", HA.style "width" (String.fromFloat pct ++ "%") ] []
                :: List.map (\m -> span [ class "og-meter-mark", HA.style "left" (String.fromFloat m ++ "%") ] []) [ 25, 50, 75, 90 ]
            )
        , if result.savingsPerYear > 0 then
            p [ class "og-meter-save" ] [ text (trv shared "offgrid.meter.save" "Saves about {v} a year" [ ( "v", money shared model result.savingsPerYear ) ]) ]

          else
            text ""
        , overBudget shared model
        ]


{-| When the plan on the house costs more than the budget, say so (the meter,
level 9).
-}
overBudget : Shared -> Model -> Html Msg
overBudget shared model =
    case numMaybe "budget" model of
        Just b ->
            let
                c =
                    planCost model
            in
            if b > 0 && c > b + 0.5 then
                p [ class "og-over", testid "og-over-budget" ]
                    [ text (trv shared "offgrid.overBudget" "Your plan: {cost}, {over} over your budget." [ ( "cost", money shared model c ), ( "over", money shared model (c - b) ) ]) ]

            else
                text ""

        Nothing ->
            text ""


badges : Shared -> Model -> Sim.Result -> Html Msg
badges shared model result =
    let
        list =
            List.filterMap identity
                [ if List.length (validBills model) >= 3 then
                    Just ( "🕵️", tr shared "offgrid.badge.detective" "Energy detective" )

                  else
                    Nothing
                , if List.any (\a -> a.count > 0) model.appliances || model.peakMeasured then
                    Just ( "⚡", tr shared "offgrid.badge.power" "Power aware" )

                  else
                    Nothing
                , if loadedClimate model /= Nothing then
                    Just ( "🌤️", tr shared "offgrid.badge.weather" "Weather watcher" )

                  else
                    Nothing
                ]
                ++ (if model.unlocked >= 9 && hasPlan model then
                        [ ( "🏁", tr shared "offgrid.badge.ready" "Plan ready" ) ]

                    else
                        []
                   )
                ++ (List.filter (\m -> result.offGridPct >= toFloat m - 0.5 && result.useKwh > 0) [ 25, 50, 75, 90, 100 ]
                        |> List.map (\m -> ( "🏅", String.fromInt m ++ "% " ++ tr shared "offgrid.badge.offgrid" "off-grid" ))
                   )
    in
    if List.isEmpty list then
        text ""

    else
        div [ class "og-badges", testid "og-badges" ] (List.map (\( i, t ) -> span [ class "og-badge" ] [ text (i ++ " " ++ t) ]) list)


resetControl : Shared -> Model -> Html Msg
resetControl shared model =
    if model.confirmReset then
        div [ class "og-reset-confirm", testid "og-reset-confirm" ]
            [ span [] [ text (tr shared "offgrid.reset.ask" "Delete this plan and start over?") ]
            , button [ class "og-btn og-btn-danger og-btn-sm", onClick Reset, testid "og-reset-yes" ] [ text (tr shared "offgrid.reset.yes" "Yes, delete") ]
            , button [ class "og-btn og-btn-ghost og-btn-sm", onClick (AskReset False), testid "og-reset-no" ] [ text (tr shared "offgrid.reset.no" "Cancel") ]
            ]

    else
        button [ class "og-btn og-btn-ghost", onClick (AskReset True), testid "og-reset" ] [ text (tr shared "offgrid.reset" "Start over") ]
