module Pages.Dashboard.Types exposing
    ( Filter(..)
    , Forecast
    , Model
    , Msg(..)
    , Overview
    , OverviewPoint
    , Picker
    , RuleDialog
    , Shine
    , Storm
    , SummaryMode(..)
    , ThemeMode(..)
    , WeatherHour
    , emptyForecast
    , emptyOverview
    , rangeDays
    , ranges
    )

import Api exposing (Device)
import Dict exposing (Dict)
import Http
import Json.Decode as D
import Pages.Dashboard.Energy exposing (ChartHistory, DailyEnergy, SocMark, TodayEnergy)
import Set exposing (Set)
import Ui.DashboardChart exposing (Click)


type ThemeMode
    = Auto
    | Day
    | Night


type SummaryMode
    = Live
    | Today


type Filter
    = FAll
    | FOn
    | FOff
    | FNoData


{-| Preset ranges shared by the Energy Overview and Shine charts ("custom" aside).
-}
ranges : List String
ranges =
    [ "1d", "3d", "7d", "14d", "30d" ]


rangeDays : String -> Int
rangeDays r =
    case r of
        "3d" ->
            3

        "7d" ->
            7

        "14d" ->
            14

        "30d" ->
            30

        _ ->
            1


type alias Shine =
    { deviceId : String
    , range : String
    , customFrom : String
    , customTo : String
    , data : Maybe ChartHistory
    , loading : Bool
    , error : Maybe String
    , visible : Set String
    , socMarks : List SocMark
    , showSocMarks : Bool
    , calendarCollapsed : Bool
    , hover : Maybe Int
    , req : Int
    }


type alias OverviewPoint =
    { timestamp : Int
    , pv : Maybe Float
    , out : Maybe Float
    , soc : Maybe Float
    }


type alias Picker =
    { time : String
    , values : List ( String, Float )
    , x : Float
    , y : Float
    }


type alias Overview =
    { range : String
    , customFrom : String
    , customTo : String
    , points : List OverviewPoint
    , loading : Bool
    , lastUpdated : Maybe Int
    , daily : List DailyEnergy
    , calendarCollapsed : Bool
    , picker : Maybe Picker
    , hover : Maybe Int
    , req : Int
    , pending : Dict String (List ( Int, Float ))
    -- The last refresh failed (what is shown is the previous data).
    , failed : Bool
    }


emptyOverview : Overview
emptyOverview =
    { range = "1d", customFrom = "", customTo = "", points = [], loading = True, lastUpdated = Nothing, daily = [], calendarCollapsed = False, picker = Nothing, hover = Nothing, req = 0, pending = Dict.empty, failed = False }


type alias WeatherHour =
    { timestamp : Int, cloudCover : Float, precipitation : Float }


type alias Storm =
    { severity : Int, hoursToStorm : Float, label : String, color : String }


type alias Forecast =
    { loading : Bool
    , failed : Bool
    , solar : List ( Int, Float )
    , dailyTotals : List ( String, Float )
    , weather : List WeatherHour
    , current : Maybe D.Value
    , storm : Maybe Storm
    , hoverSolar : Maybe Int
    , hoverWeather : Maybe Int
    , solarDone : Maybe Bool
    , weatherDone : Maybe Bool
    }


emptyForecast : Forecast
emptyForecast =
    { loading = True, failed = False, solar = [], dailyTotals = [], weather = [], current = Nothing, storm = Nothing, hoverSolar = Nothing, hoverWeather = Nothing, solarDone = Nothing, weatherDone = Nothing }


type alias RuleDialog =
    { deviceId : String
    , label : String
    , name : String
    , conditionDevice : String
    , metric : String
    , operator : String
    , value : String
    , actionType : String
    , message : String
    , devices : Maybe (List Device)
    , saving : Bool
    , error : Maybe String
    }


type alias Model =
    { themeMode : ThemeMode
    , summaryMode : SummaryMode
    , popup : Maybe String
    , today : TodayEnergy
    , hubId : Maybe String
    , filter : Filter
    , overrides : Dict String Bool
    , tileBusy : Set String
    , tileErrors : Dict String String
    , dialogBusy : Maybe String
    , dialogError : Maybe String
    , dialogOk : Maybe String
    , live : Bool
    , showSettings : Bool
    , snapTs : Int
    , deviceKey : String
    , shines : List Shine
    , primaryId : Maybe String
    , overview : Overview
    , forecast : Forecast
    , ruleDialog : Maybe RuleDialog
    , price : Float
    , currency : String
    , width : Maybe Float
    , now : Int
    , confirmSeq : Int
    , pendingConfirm : Maybe ( String, String, String ) -- (confirm id, device id, action key)
    }


type Msg
    = SyncDevices
    | Tick Int
    | MinuteTick Int
    | Width Float
    | FromJs D.Value
    | SetThemeMode ThemeMode
    | SetSummaryMode SummaryMode
    | OpenPopup String
    | ClosePopup
    | NoOp
    | SetFilter Filter
    | Toggle String Bool -- device, turn on?
    | ToggleDone String Bool (Result Http.Error ())
    | DialogToggle String Bool
    | DialogAction String String -- device, action key
    | ConfirmAnswer ( String, Bool )
    | DialogDone String String (Maybe Bool) (Result Http.Error ())
    | ClearOk String
    | ToggleLive
    | RefreshSnapshot
    | SnapAt Int
    | ShowSettings Bool
    | GotSettings (Result Http.Error (Dict String D.Value))
    | GotToday (Result Http.Error ChartHistory)
    | RefreshToday
      -- Shine
    | ShineRange String String
    | ShineRetry String
    | ShineCustom String Bool String -- device, isFrom, value
    | GotShine String Int (Result Http.Error ChartHistory)
    | GotShineSoc String Int (Result Http.Error (List ( Int, Float )))
    | ShineToggleSeries String String
    | ShineToggleMarks String
    | ShineCollapse String
    | ShineHover String (Maybe Int)
      -- Energy overview
    | OverviewRange String
    | OverviewRetry
    | OverviewCustom Bool String
    | OverviewRefresh
    | OverviewDailyRefresh
    | GotOverviewSeries Int String (Result Http.Error (List ( Int, Float )))
    | GotOverviewDaily Int (Result Http.Error ChartHistory)
    | GotOverviewDailyReadings Int (Result Http.Error (List ( Int, Float )))
    | OverviewCollapse
    | OverviewHover (Maybe Int)
    | OverviewClick Click
    | ClosePicker
    | PickSeries String Float
      -- Forecast
    | ForecastRefresh
    | GotSolar (Result Http.Error D.Value)
    | GotWeather (Result Http.Error D.Value)
    | ForecastHover Bool (Maybe Int)
      -- Rule dialog
    | CloseRuleDialog
    | GotRuleDevices (Result Http.Error (List Device))
    | RuleName String
    | RuleDevice String
    | RuleMetric String
    | RuleOperator String
    | RuleValue String
    | RuleActionType String
    | RuleMessage String
    | SaveRule
    | RuleSaved (Result Http.Error D.Value)
