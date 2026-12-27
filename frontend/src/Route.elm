module Route exposing (Tab(..), all, fromPath, toPath)

{-| Which page an address shows (same paths as the original dashboard).
Unknown paths open the Energy Flow home.
-}


type Tab
    = EnergyFlow
    | Safety
    | Dashboard
    | Central
    | DeviceMap
    | Planner
    | OffGrid
    | TvCast
    | GettingStarted
    | Devices
    | AddDevice
    | Library
    | Maintenance
    | Cameras
    | Payback
    | Rules
    | Events
    | Settings


all : List Tab
all =
    [ EnergyFlow, Safety, Dashboard, Central, DeviceMap, Planner, OffGrid, TvCast, GettingStarted, Devices, AddDevice, Library, Maintenance, Cameras, Payback, Rules, Events, Settings ]


toPath : Tab -> String
toPath tab =
    case tab of
        EnergyFlow ->
            "/"

        Safety ->
            "/safety"

        Dashboard ->
            "/dashboard"

        Central ->
            "/central"

        DeviceMap ->
            "/device-map"

        Planner ->
            "/planner"

        OffGrid ->
            "/planner/off-grid"

        TvCast ->
            "/tv-cast"

        GettingStarted ->
            "/getting-started"

        Devices ->
            "/devices"

        AddDevice ->
            "/devices/add"

        Library ->
            "/library"

        Maintenance ->
            "/maintenance"

        Cameras ->
            "/cameras"

        Payback ->
            "/payback"

        Rules ->
            "/rules"

        Events ->
            "/events"

        Settings ->
            "/settings"


{-| Lower-cased, trailing slash ignored (but "/" kept).
-}
fromPath : String -> Tab
fromPath raw =
    let
        lower =
            String.toLower raw

        p =
            if String.length lower > 1 && String.endsWith "/" lower then
                String.dropRight 1 lower

            else
                lower
    in
    all
        |> List.filter (\t -> toPath t == p)
        |> List.head
        |> Maybe.withDefault EnergyFlow
