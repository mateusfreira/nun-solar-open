module Pages.Settings.Defs exposing (Group, SettingDef, groupSlug, groups)

{-| The settings the Settings page edits, grouped like the original dashboard.
-}


type alias SettingDef =
    { key : String
    , label : String
    , kind : String -- text | number | password | select
    , placeholder : String
    , options : List ( String, String )
    , unit : Maybe String
    , hint : Maybe String
    }


type alias Group =
    { title : String
    , description : Maybe String
    , settings : List SettingDef
    }


{-| "Energy & Currency" → "energy-and-currency" (stable test ids).
-}
groupSlug : String -> String
groupSlug title =
    let
        step c ( acc, lastDash ) =
            if Char.isLower c || Char.isDigit c then
                ( acc ++ String.fromChar c, False )

            else if lastDash then
                ( acc, True )

            else
                ( acc ++ "-", True )
    in
    title
        |> String.toLower
        |> String.replace "&" "and"
        |> String.toList
        |> List.foldl step ( "", False )
        |> Tuple.first
        |> trimDashes


trimDashes : String -> String
trimDashes s =
    let
        s1 =
            if String.startsWith "-" s then
                String.dropLeft 1 s

            else
                s
    in
    if String.endsWith "-" s1 then
        String.dropRight 1 s1

    else
        s1


groups : List Group
groups =
    [ { title = "Energy & Currency"
      , description = Just "Configure electricity pricing to calculate savings."
      , settings =
              [ { key = "electricity_price", label = "Electricity Price", kind = "number", placeholder = "0.85", options = [], unit = Just "/kWh", hint = Just "Price per kWh in your local currency" }
              , { key = "currency", label = "Currency Symbol", kind = "text", placeholder = "R$", options = [], unit = Nothing, hint = Nothing }
              , { key = "co2_factor", label = "CO2 Factor", kind = "number", placeholder = "0.4", options = [], unit = Just "kg/kWh", hint = Just "kg CO2 offset per kWh of solar (Brazil avg: 0.4)" }
              ]
      }
    , { title = "Solar Installation"
      , description = Just "Location and panel setup for production forecasts and weather alerts."
      , settings =
              [ { key = "solar_lat", label = "Latitude", kind = "number", placeholder = "-22.9", options = [], unit = Nothing, hint = Just "Decimal degrees (e.g. -22.9068 for Rio)" }
              , { key = "solar_lon", label = "Longitude", kind = "number", placeholder = "-43.1", options = [], unit = Nothing, hint = Just "Decimal degrees (e.g. -43.1729 for Rio)" }
              , { key = "solar_tilt", label = "Panel Tilt", kind = "number", placeholder = "20", options = [], unit = Just "degrees", hint = Just "0 = flat, 90 = vertical" }
              , { key = "solar_azimuth", label = "Panel Azimuth", kind = "number", placeholder = "0", options = [], unit = Just "degrees", hint = Just "0 = south, -90 = east, 90 = west" }
              , { key = "solar_kwp", label = "System Size", kind = "number", placeholder = "5.0", options = [], unit = Just "kWp", hint = Just "Total installed PV capacity in kilowatt-peak" }
              ]
      }
    , { title = "Timezone"
      , description = Nothing
      , settings =
              [ { key = "timezone", label = "Timezone", kind = "text", placeholder = "America/Sao_Paulo", options = [], unit = Nothing, hint = Just "IANA timezone (e.g. America/New_York, Europe/London)" }
              ]
      }
    , { title = "Tuya API"
      , description = Just "Credentials for Tuya cloud device discovery."
      , settings =
              [ { key = "tuya_access_key", label = "Access Key", kind = "password", placeholder = "Tuya Access Key", options = [], unit = Nothing, hint = Nothing }
              , { key = "tuya_secret_key", label = "Secret Key", kind = "password", placeholder = "Tuya Secret Key", options = [], unit = Nothing, hint = Nothing }
              , { key = "tuya_base_url", label = "API Base URL", kind = "text", placeholder = "https://openapi.tuyaus.com", options = [], unit = Nothing, hint = Nothing }
              ]
      }
    , { title = "EcoFlow API"
      , description = Just "Credentials for EcoFlow device integration."
      , settings =
              [ { key = "ecoflow_access_key", label = "Access Key", kind = "password", placeholder = "EcoFlow Access Key", options = [], unit = Nothing, hint = Nothing }
              , { key = "ecoflow_secret_key", label = "Secret Key", kind = "password", placeholder = "EcoFlow Secret Key", options = [], unit = Nothing, hint = Nothing }
              , { key = "ecoflow_host", label = "API Host", kind = "text", placeholder = "https://api-e.ecoflow.com", options = [], unit = Nothing, hint = Nothing }
              ]
      }
    , { title = "Felicity Cloud (FSolar)"
      , description = Just "Credentials for the Felicity Shine / FSolar cloud API."
      , settings =
              [ { key = "felicity_cloud_user", label = "Username", kind = "text", placeholder = "FSolar username", options = [], unit = Nothing, hint = Nothing }
              , { key = "felicity_cloud_password", label = "Password", kind = "password", placeholder = "FSolar password", options = [], unit = Nothing, hint = Nothing }
              , { key = "felicity_cloud_plant_id", label = "Plant ID", kind = "text", placeholder = "Station/Plant ID", options = [], unit = Nothing, hint = Nothing }
              , { key = "felicity_cloud_token", label = "Token (optional)", kind = "password", placeholder = "Pre-authenticated token", options = [], unit = Nothing, hint = Just "If set, username/password are ignored" }
              ]
      }
    , { title = "Telegram Notifications"
      , description = Just "Bot credentials for Telegram messages from automation rules, plus the two-way bot: allowed chats can talk to Freira (questions, commands with confirmation, camera photos, photo questions, voice notes)."
      , settings =
              [ { key = "telegram_bot_token", label = "Bot Token", kind = "password", placeholder = "123456:ABC-DEF...", options = [], unit = Nothing, hint = Just "Token from @BotFather" }
              , { key = "telegram_chat_id", label = "Default Chat ID", kind = "text", placeholder = "-1001234567890", options = [], unit = Nothing, hint = Just "Chat/group ID where messages are sent" }
              , { key = "telegram_bot_enabled", label = "Inbound bot (talk to Freira)", kind = "select", placeholder = "", options = [ ( "1", "On" ), ( "0", "Off" ) ], unit = Nothing, hint = Just "Long polling; answers only the allowed chats" }
              , { key = "telegram_allowed_chat_ids", label = "Allowed chat IDs", kind = "text", placeholder = "111111111, 222222222", options = [], unit = Nothing, hint = Just "Comma list. Empty = the bot answers nobody (deny by default). Alerts still go to the Chat ID above. Groups not listed are left." }
              , { key = "telegram_allowed_user_ids", label = "Allowed user IDs in groups", kind = "text", placeholder = "111111111", options = [], unit = Nothing, hint = Just "In allowed groups only these people are answered (empty = nobody)" }
              ]
      }
    , { title = "Server Battery"
      , description = Just "Telegram alert before a homelab server runs out of battery (nun-server and mac-server are laptops), again every further 10 points, and when a server stops reporting. nun-server is read directly; other servers report every minute (scripts/server-power/install-mac.sh)."
      , settings =
              [ { key = "server_battery_alerts_enabled", label = "Battery alerts", kind = "select", placeholder = "", options = [ ( "1", "On" ), ( "0", "Off" ) ], unit = Nothing, hint = Nothing }
              , { key = "server_battery_alert_threshold", label = "Alert below", kind = "number", placeholder = "80", options = [], unit = Just "%", hint = Just "Battery level that triggers the alert" }
              , { key = "server_battery_stale_minutes", label = "Offline after", kind = "number", placeholder = "10", options = [], unit = Just "min", hint = Just "No report for this long = \"stopped reporting\" alert (0 = off)" }
              ]
      }
    , { title = "TV Dashboard"
      , description = Just "The big-screen page shown on Chromecasts and smart TVs. Choose the house photo here: it sits behind that page and behind the Energy Flow home page. Send the page to a TV from the TV page in the sidebar."
      , settings = []
      }
    , { title = "Google Nest"
      , description = Just "Nest cameras via Google’s Smart Device Management API. Requires a one-time $5 Device Access registration, a GCP project with the SDM + Pub/Sub APIs enabled, an OAuth web client, and a Pub/Sub topic linked in the Device Access Console."
      , settings =
              [ { key = "nest_client_id", label = "OAuth Client ID", kind = "password", placeholder = "xxxx.apps.googleusercontent.com", options = [], unit = Nothing, hint = Nothing }
              , { key = "nest_client_secret", label = "OAuth Client Secret", kind = "password", placeholder = "Client secret", options = [], unit = Nothing, hint = Nothing }
              , { key = "nest_project_id", label = "Device Access Project ID", kind = "text", placeholder = "UUID from the Device Access Console", options = [], unit = Nothing, hint = Just "Not the GCP project id" }
              , { key = "nest_gcp_project_id", label = "GCP Project ID", kind = "text", placeholder = "my-gcp-project", options = [], unit = Nothing, hint = Nothing }
              , { key = "nest_pubsub_topic", label = "Pub/Sub Topic", kind = "text", placeholder = "projects/my-gcp-project/topics/nest-events", options = [], unit = Nothing, hint = Just "Full topic name, also entered in the Device Access Console" }
              ]
      }
    , { title = "Cameras"
      , description = Just "Applies to every camera (Google Nest and Intelbras/ONVIF): how long a motion or person event stays active for automation rules, and how much event media (snapshots, clips) is kept on disk. Intelbras cameras are added on the Cameras page by IP."
      , settings =
              [ { key = "nest_event_reset_seconds", label = "Event active window", kind = "number", placeholder = "60", options = [], unit = Just "s", hint = Just "How long motion/person stays \"on\" for automation rules" }
              , { key = "nest_media_retention_days", label = "Media retention", kind = "number", placeholder = "7", options = [], unit = Just "days", hint = Nothing }
              , { key = "nest_media_max_mb", label = "Media size cap", kind = "number", placeholder = "512", options = [], unit = Just "MB", hint = Nothing }
              ]
      }
    , { title = "Assistant & Library LLM"
      , description = Just "Which model answers Offgrid Library questions by default: Claude (Anthropic API) or the local Ollama server on the homelab. The voice assistant and manual code-table reading always use Claude."
      , settings =
              [ { key = "freira_enabled", label = "Freira assistant (beta)", kind = "select", placeholder = "", options = [ ( "0", "Off" ), ( "1", "On" ) ], unit = Nothing, hint = Just "Floating Freira bubble with chat and voice on every page" }
              , { key = "llm_provider", label = "Default answer engine", kind = "select", placeholder = "", options = [ ( "claude", "Claude (Anthropic API)" ), ( "ollama", "Local (Ollama on the homelab)" ) ], unit = Nothing, hint = Just "Can be overridden per question in the Library" }
              , { key = "anthropic_api_key", label = "Anthropic API Key", kind = "password", placeholder = "sk-ant-…", options = [], unit = Nothing, hint = Nothing }
              , { key = "anthropic_model", label = "Claude model", kind = "text", placeholder = "claude-sonnet-5", options = [], unit = Nothing, hint = Nothing }
              , { key = "ollama_url", label = "Ollama URL", kind = "text", placeholder = "http://mac-server:11434", options = [], unit = Nothing, hint = Just "Must be reachable from the server (tailnet IP works best inside the container)" }
              , { key = "ollama_model", label = "Ollama model", kind = "text", placeholder = "qwen3.5-4t:4b", options = [], unit = Nothing, hint = Just "Must be pulled on the Ollama host; called with thinking off" }
              ]
      }
    , { title = "Polling Intervals"
      , description = Just "How often collectors fetch data from devices (in seconds)."
      , settings =
              [ { key = "felicity_poll_interval", label = "Felicity (local)", kind = "number", placeholder = "5", options = [], unit = Just "s", hint = Nothing }
              , { key = "felicity_cloud_poll_interval", label = "Felicity Cloud", kind = "number", placeholder = "60", options = [], unit = Just "s", hint = Nothing }
              , { key = "ecoflow_poll_interval", label = "EcoFlow", kind = "number", placeholder = "10", options = [], unit = Just "s", hint = Nothing }
              , { key = "tuya_poll_interval", label = "Tuya", kind = "number", placeholder = "60", options = [], unit = Just "s", hint = Nothing }
              ]
      }
    , { title = "Data Retention"
      , description = Just "How long to keep historical data before cleanup."
      , settings =
              [ { key = "data_retention_days", label = "Readings", kind = "number", placeholder = "30", options = [], unit = Just "days", hint = Nothing }
              , { key = "chart_cache_retention_days", label = "Chart Cache", kind = "number", placeholder = "10000", options = [], unit = Just "days", hint = Nothing }
              ]
      }
    ]
