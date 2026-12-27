module PageDispatch exposing (PageModel(..), PageMsg(..), eventPage, initPage, subsPage, updatePage, viewPage)

{-| Generated wiring of every page module (see Shared for the interface).
-}

import Html exposing (Html)
import Pages.EnergyFlow
import Pages.Dashboard
import Pages.Central
import Pages.DeviceMap
import Pages.Planner
import Pages.OffGrid
import Pages.TvCast
import Pages.GettingStarted
import Pages.Devices
import Pages.AddDevice
import Pages.Library
import Pages.Maintenance
import Pages.Cameras
import Pages.Payback
import Pages.Rules
import Pages.Safety
import Pages.Events
import Pages.Settings
import Pages.Tv
import Route exposing (Tab(..))
import Shared exposing (Effect, Shared)


type PageModel
    = EnergyFlowPage Pages.EnergyFlow.Model
    | DashboardPage Pages.Dashboard.Model
    | CentralPage Pages.Central.Model
    | DeviceMapPage Pages.DeviceMap.Model
    | PlannerPage Pages.Planner.Model
    | OffGridPage Pages.OffGrid.Model
    | TvCastPage Pages.TvCast.Model
    | GettingStartedPage Pages.GettingStarted.Model
    | DevicesPage Pages.Devices.Model
    | AddDevicePage Pages.AddDevice.Model
    | LibraryPage Pages.Library.Model
    | MaintenancePage Pages.Maintenance.Model
    | CamerasPage Pages.Cameras.Model
    | PaybackPage Pages.Payback.Model
    | RulesPage Pages.Rules.Model
    | SafetyPage Pages.Safety.Model
    | EventsPage Pages.Events.Model
    | SettingsPage Pages.Settings.Model
    | TvPage Pages.Tv.Model


type PageMsg
    = EnergyFlowMsg Pages.EnergyFlow.Msg
    | DashboardMsg Pages.Dashboard.Msg
    | CentralMsg Pages.Central.Msg
    | DeviceMapMsg Pages.DeviceMap.Msg
    | PlannerMsg Pages.Planner.Msg
    | OffGridMsg Pages.OffGrid.Msg
    | TvCastMsg Pages.TvCast.Msg
    | GettingStartedMsg Pages.GettingStarted.Msg
    | DevicesMsg Pages.Devices.Msg
    | AddDeviceMsg Pages.AddDevice.Msg
    | LibraryMsg Pages.Library.Msg
    | MaintenanceMsg Pages.Maintenance.Msg
    | CamerasMsg Pages.Cameras.Msg
    | PaybackMsg Pages.Payback.Msg
    | RulesMsg Pages.Rules.Msg
    | SafetyMsg Pages.Safety.Msg
    | EventsMsg Pages.Events.Msg
    | SettingsMsg Pages.Settings.Msg
    | TvMsg Pages.Tv.Msg


initPage : Shared -> Bool -> Tab -> ( PageModel, Cmd PageMsg )
initPage shared isTv tab =
    if isTv then
        Pages.Tv.init shared |> Tuple.mapBoth TvPage (Cmd.map TvMsg)

    else
        case tab of
            EnergyFlow ->
                Pages.EnergyFlow.init shared |> Tuple.mapBoth EnergyFlowPage (Cmd.map EnergyFlowMsg)

            Dashboard ->
                Pages.Dashboard.init shared |> Tuple.mapBoth DashboardPage (Cmd.map DashboardMsg)

            Central ->
                Pages.Central.init shared |> Tuple.mapBoth CentralPage (Cmd.map CentralMsg)

            DeviceMap ->
                Pages.DeviceMap.init shared |> Tuple.mapBoth DeviceMapPage (Cmd.map DeviceMapMsg)

            Planner ->
                Pages.Planner.init shared |> Tuple.mapBoth PlannerPage (Cmd.map PlannerMsg)

            OffGrid ->
                Pages.OffGrid.init shared |> Tuple.mapBoth OffGridPage (Cmd.map OffGridMsg)

            TvCast ->
                Pages.TvCast.init shared |> Tuple.mapBoth TvCastPage (Cmd.map TvCastMsg)

            GettingStarted ->
                Pages.GettingStarted.init shared |> Tuple.mapBoth GettingStartedPage (Cmd.map GettingStartedMsg)

            Devices ->
                Pages.Devices.init shared |> Tuple.mapBoth DevicesPage (Cmd.map DevicesMsg)

            AddDevice ->
                Pages.AddDevice.init shared |> Tuple.mapBoth AddDevicePage (Cmd.map AddDeviceMsg)

            Library ->
                Pages.Library.init shared |> Tuple.mapBoth LibraryPage (Cmd.map LibraryMsg)

            Maintenance ->
                Pages.Maintenance.init shared |> Tuple.mapBoth MaintenancePage (Cmd.map MaintenanceMsg)

            Cameras ->
                Pages.Cameras.init shared |> Tuple.mapBoth CamerasPage (Cmd.map CamerasMsg)

            Payback ->
                Pages.Payback.init shared |> Tuple.mapBoth PaybackPage (Cmd.map PaybackMsg)

            Rules ->
                Pages.Rules.init shared |> Tuple.mapBoth RulesPage (Cmd.map RulesMsg)

            Safety ->
                Pages.Safety.init shared |> Tuple.mapBoth SafetyPage (Cmd.map SafetyMsg)

            Events ->
                Pages.Events.init shared |> Tuple.mapBoth EventsPage (Cmd.map EventsMsg)

            Settings ->
                Pages.Settings.init shared |> Tuple.mapBoth SettingsPage (Cmd.map SettingsMsg)


updatePage : Shared -> PageMsg -> PageModel -> ( PageModel, Cmd PageMsg, List Effect )
updatePage shared msg page =
    case ( msg, page ) of
        ( EnergyFlowMsg m, EnergyFlowPage pm ) ->
            Pages.EnergyFlow.update shared m pm |> wrap3 EnergyFlowPage EnergyFlowMsg

        ( DashboardMsg m, DashboardPage pm ) ->
            Pages.Dashboard.update shared m pm |> wrap3 DashboardPage DashboardMsg

        ( CentralMsg m, CentralPage pm ) ->
            Pages.Central.update shared m pm |> wrap3 CentralPage CentralMsg

        ( DeviceMapMsg m, DeviceMapPage pm ) ->
            Pages.DeviceMap.update shared m pm |> wrap3 DeviceMapPage DeviceMapMsg

        ( PlannerMsg m, PlannerPage pm ) ->
            Pages.Planner.update shared m pm |> wrap3 PlannerPage PlannerMsg

        ( OffGridMsg m, OffGridPage pm ) ->
            Pages.OffGrid.update shared m pm |> wrap3 OffGridPage OffGridMsg

        ( TvCastMsg m, TvCastPage pm ) ->
            Pages.TvCast.update shared m pm |> wrap3 TvCastPage TvCastMsg

        ( GettingStartedMsg m, GettingStartedPage pm ) ->
            Pages.GettingStarted.update shared m pm |> wrap3 GettingStartedPage GettingStartedMsg

        ( DevicesMsg m, DevicesPage pm ) ->
            Pages.Devices.update shared m pm |> wrap3 DevicesPage DevicesMsg

        ( AddDeviceMsg m, AddDevicePage pm ) ->
            Pages.AddDevice.update shared m pm |> wrap3 AddDevicePage AddDeviceMsg

        ( LibraryMsg m, LibraryPage pm ) ->
            Pages.Library.update shared m pm |> wrap3 LibraryPage LibraryMsg

        ( MaintenanceMsg m, MaintenancePage pm ) ->
            Pages.Maintenance.update shared m pm |> wrap3 MaintenancePage MaintenanceMsg

        ( CamerasMsg m, CamerasPage pm ) ->
            Pages.Cameras.update shared m pm |> wrap3 CamerasPage CamerasMsg

        ( PaybackMsg m, PaybackPage pm ) ->
            Pages.Payback.update shared m pm |> wrap3 PaybackPage PaybackMsg

        ( RulesMsg m, RulesPage pm ) ->
            Pages.Rules.update shared m pm |> wrap3 RulesPage RulesMsg

        ( SafetyMsg m, SafetyPage pm ) ->
            Pages.Safety.update shared m pm |> wrap3 SafetyPage SafetyMsg

        ( EventsMsg m, EventsPage pm ) ->
            Pages.Events.update shared m pm |> wrap3 EventsPage EventsMsg

        ( SettingsMsg m, SettingsPage pm ) ->
            Pages.Settings.update shared m pm |> wrap3 SettingsPage SettingsMsg

        ( TvMsg m, TvPage pm ) ->
            Pages.Tv.update shared m pm |> wrap3 TvPage TvMsg

        _ ->
            ( page, Cmd.none, [] )


wrap3 : (a -> PageModel) -> (b -> PageMsg) -> ( a, Cmd b, List Effect ) -> ( PageModel, Cmd PageMsg, List Effect )
wrap3 toModel toMsg ( m, c, e ) =
    ( toModel m, Cmd.map toMsg c, e )


viewPage : Shared -> PageModel -> Html PageMsg
viewPage shared page =
    case page of
        EnergyFlowPage m ->
            Html.map EnergyFlowMsg (Pages.EnergyFlow.view shared m)

        DashboardPage m ->
            Html.map DashboardMsg (Pages.Dashboard.view shared m)

        CentralPage m ->
            Html.map CentralMsg (Pages.Central.view shared m)

        DeviceMapPage m ->
            Html.map DeviceMapMsg (Pages.DeviceMap.view shared m)

        PlannerPage m ->
            Html.map PlannerMsg (Pages.Planner.view shared m)

        OffGridPage m ->
            Html.map OffGridMsg (Pages.OffGrid.view shared m)

        TvCastPage m ->
            Html.map TvCastMsg (Pages.TvCast.view shared m)

        GettingStartedPage m ->
            Html.map GettingStartedMsg (Pages.GettingStarted.view shared m)

        DevicesPage m ->
            Html.map DevicesMsg (Pages.Devices.view shared m)

        AddDevicePage m ->
            Html.map AddDeviceMsg (Pages.AddDevice.view shared m)

        LibraryPage m ->
            Html.map LibraryMsg (Pages.Library.view shared m)

        MaintenancePage m ->
            Html.map MaintenanceMsg (Pages.Maintenance.view shared m)

        CamerasPage m ->
            Html.map CamerasMsg (Pages.Cameras.view shared m)

        PaybackPage m ->
            Html.map PaybackMsg (Pages.Payback.view shared m)

        RulesPage m ->
            Html.map RulesMsg (Pages.Rules.view shared m)

        SafetyPage m ->
            Html.map SafetyMsg (Pages.Safety.view shared m)

        EventsPage m ->
            Html.map EventsMsg (Pages.Events.view shared m)

        SettingsPage m ->
            Html.map SettingsMsg (Pages.Settings.view shared m)

        TvPage m ->
            Html.map TvMsg (Pages.Tv.view shared m)


subsPage : Shared -> PageModel -> Sub PageMsg
subsPage shared page =
    case page of
        EnergyFlowPage m ->
            Sub.map EnergyFlowMsg (Pages.EnergyFlow.subscriptions shared m)

        DashboardPage m ->
            Sub.map DashboardMsg (Pages.Dashboard.subscriptions shared m)

        CentralPage m ->
            Sub.map CentralMsg (Pages.Central.subscriptions shared m)

        DeviceMapPage m ->
            Sub.map DeviceMapMsg (Pages.DeviceMap.subscriptions shared m)

        PlannerPage m ->
            Sub.map PlannerMsg (Pages.Planner.subscriptions shared m)

        OffGridPage m ->
            Sub.map OffGridMsg (Pages.OffGrid.subscriptions shared m)

        TvCastPage m ->
            Sub.map TvCastMsg (Pages.TvCast.subscriptions shared m)

        GettingStartedPage m ->
            Sub.map GettingStartedMsg (Pages.GettingStarted.subscriptions shared m)

        DevicesPage m ->
            Sub.map DevicesMsg (Pages.Devices.subscriptions shared m)

        AddDevicePage m ->
            Sub.map AddDeviceMsg (Pages.AddDevice.subscriptions shared m)

        LibraryPage m ->
            Sub.map LibraryMsg (Pages.Library.subscriptions shared m)

        MaintenancePage m ->
            Sub.map MaintenanceMsg (Pages.Maintenance.subscriptions shared m)

        CamerasPage m ->
            Sub.map CamerasMsg (Pages.Cameras.subscriptions shared m)

        PaybackPage m ->
            Sub.map PaybackMsg (Pages.Payback.subscriptions shared m)

        RulesPage m ->
            Sub.map RulesMsg (Pages.Rules.subscriptions shared m)

        SafetyPage m ->
            Sub.map SafetyMsg (Pages.Safety.subscriptions shared m)

        EventsPage m ->
            Sub.map EventsMsg (Pages.Events.subscriptions shared m)

        SettingsPage m ->
            Sub.map SettingsMsg (Pages.Settings.subscriptions shared m)

        TvPage m ->
            Sub.map TvMsg (Pages.Tv.subscriptions shared m)


eventPage : Shared.Event -> PageModel -> Maybe PageMsg
eventPage e page =
    case page of
        EnergyFlowPage _ ->
            Pages.EnergyFlow.onEvent e |> Maybe.map EnergyFlowMsg

        DashboardPage _ ->
            Pages.Dashboard.onEvent e |> Maybe.map DashboardMsg

        CentralPage _ ->
            Pages.Central.onEvent e |> Maybe.map CentralMsg

        DeviceMapPage _ ->
            Pages.DeviceMap.onEvent e |> Maybe.map DeviceMapMsg

        PlannerPage _ ->
            Pages.Planner.onEvent e |> Maybe.map PlannerMsg

        OffGridPage _ ->
            Pages.OffGrid.onEvent e |> Maybe.map OffGridMsg

        TvCastPage _ ->
            Pages.TvCast.onEvent e |> Maybe.map TvCastMsg

        GettingStartedPage _ ->
            Pages.GettingStarted.onEvent e |> Maybe.map GettingStartedMsg

        DevicesPage _ ->
            Pages.Devices.onEvent e |> Maybe.map DevicesMsg

        AddDevicePage _ ->
            Pages.AddDevice.onEvent e |> Maybe.map AddDeviceMsg

        LibraryPage _ ->
            Pages.Library.onEvent e |> Maybe.map LibraryMsg

        MaintenancePage _ ->
            Pages.Maintenance.onEvent e |> Maybe.map MaintenanceMsg

        CamerasPage _ ->
            Pages.Cameras.onEvent e |> Maybe.map CamerasMsg

        PaybackPage _ ->
            Pages.Payback.onEvent e |> Maybe.map PaybackMsg

        RulesPage _ ->
            Pages.Rules.onEvent e |> Maybe.map RulesMsg

        SafetyPage _ ->
            Pages.Safety.onEvent e |> Maybe.map SafetyMsg

        EventsPage _ ->
            Pages.Events.onEvent e |> Maybe.map EventsMsg

        SettingsPage _ ->
            Pages.Settings.onEvent e |> Maybe.map SettingsMsg

        TvPage _ ->
            Pages.Tv.onEvent e |> Maybe.map TvMsg
