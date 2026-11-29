module Pages.Devices.BatteryPresets exposing (Preset, all, byBrand, find)

{-| Battery presets for the "Battery Role" picker (React data/battery-presets.ts).
-}


type alias Preset =
    { id : String
    , brand : String
    , model : String
    , chemistry : String
    , nominalVoltage : Float
    , cells : Int
    , capacityAh : Float
    , capacityKwh : Float
    , socFullVoltage : Float
    , socEmptyVoltage : Float
    , voltageSocMap : List ( Float, Float )
    }


lfp15s : List ( Float, Float )
lfp15s =
    [ ( 42.0, 0 ), ( 45.0, 10 ), ( 48.0, 20 ), ( 48.45, 30 ), ( 48.75, 40 ), ( 48.9, 50 ), ( 49.2, 60 ), ( 49.5, 70 ), ( 49.95, 80 ), ( 50.25, 90 ), ( 54.0, 100 ) ]


all : List Preset
all =
    [ { id = "unipower-uplfp48-100-3u"
      , brand = "Unipower"
      , model = "UPLFP48-100 3U EN"
      , chemistry = "LiFePO4"
      , nominalVoltage = 48
      , cells = 15
      , capacityAh = 100
      , capacityKwh = 4.8
      , socFullVoltage = 53.0
      , socEmptyVoltage = 47.0
      , voltageSocMap = lfp15s
      }
    , { id = "generic-lifepo4-48v-16s"
      , brand = "Generic"
      , model = "LiFePO4 48V 16S"
      , chemistry = "LiFePO4"
      , nominalVoltage = 51.2
      , cells = 16
      , capacityAh = 100
      , capacityKwh = 5.12
      , socFullVoltage = 56.0
      , socEmptyVoltage = 50.0
      , voltageSocMap = [ ( 44.8, 0 ), ( 48.0, 10 ), ( 51.2, 20 ), ( 51.68, 30 ), ( 52.0, 40 ), ( 52.16, 50 ), ( 52.48, 60 ), ( 52.8, 70 ), ( 53.28, 80 ), ( 53.6, 90 ), ( 57.6, 100 ) ]
      }
    , { id = "generic-lifepo4-48v-15s"
      , brand = "Generic"
      , model = "LiFePO4 48V 15S"
      , chemistry = "LiFePO4"
      , nominalVoltage = 48
      , cells = 15
      , capacityAh = 100
      , capacityKwh = 4.8
      , socFullVoltage = 53.0
      , socEmptyVoltage = 47.0
      , voltageSocMap = lfp15s
      }
    ]


{-| Brands in first-seen order, each with its presets.
-}
byBrand : List ( String, List Preset )
byBrand =
    List.foldl
        (\p acc ->
            if List.any (\( b, _ ) -> b == p.brand) acc then
                List.map
                    (\( b, ps ) ->
                        if b == p.brand then
                            ( b, ps ++ [ p ] )

                        else
                            ( b, ps )
                    )
                    acc

            else
                acc ++ [ ( p.brand, [ p ] ) ]
        )
        []
        all


find : String -> Maybe Preset
find id =
    List.filter (\p -> p.id == id) all |> List.head
