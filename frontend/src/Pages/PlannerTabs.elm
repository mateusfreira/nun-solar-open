module Pages.PlannerTabs exposing (view)

{-| The two planners: "My system" (the analysis of a running Felicity system)
and "Off-grid Start" (for people who only have their bills).
-}

import Html exposing (Html, a, div, text)
import Html.Attributes exposing (class, classList, href)
import Shared exposing (Shared, testid)


label : Shared -> String -> String -> String
label shared key english =
    let
        v =
            Shared.t shared key
    in
    if v == key then
        english

    else
        v


view : Shared -> Bool -> Html msg
view shared offGrid =
    div [ class "og-tabs", testid "planner-tabs" ]
        [ a [ href "/planner", classList [ ( "og-tab", True ), ( "is-active", not offGrid ) ], testid "planner-tab-system" ] [ text (label shared "offgrid.tab.system" "My system") ]
        , a [ href "/planner/off-grid", classList [ ( "og-tab", True ), ( "is-active", offGrid ) ], testid "planner-tab-offgrid" ] [ text ("🌱 " ++ label shared "offgrid.tab.offgrid" "Off-grid Start") ]
        ]
