//! Status topics ("qual a bateria?", "temperatura do inversor"), dashboard
//! pages ("abre as câmeras") and typical appliance power. Words are folded.

use super::text::{fold, has_phrase};

pub struct Topic {
    pub key: &'static str,
    pub words: &'static [&'static str],
    pub metrics: &'static [&'static str],
    pub types: &'static [&'static str],
}

pub const TOPICS: &[Topic] = &[
    Topic {
        key: "inverter_temp",
        words: &["temperatura do inversor", "temperatura dos inversores", "inverter temperature", "inverter temp", "inversor esquentando", "inversor quente", "inverter hot"],
        metrics: &["inverter_stage_temperature", "inverter_temperature"],
        types: &["felicity_inverter"],
    },
    Topic { key: "car", words: &["carro", "car", "byd", "autonomia", "veiculo", "vehicle"], metrics: &["car_soc", "car_range", "car_locked", "car_fuel"], types: &["byd_car"] },
    Topic { key: "water_quality", words: &["ph", "qualidade da agua", "water quality", "oxigenio", "oxygen"], metrics: &["water_ph", "water_temperature"], types: &["tuya_sensor"] },
    Topic {
        key: "water_level",
        words: &["caixa d agua", "caixa dagua", "caixa de agua", "caixa", "reservatorio", "cisterna", "water tank", "water level", "nivel da agua", "nivel de agua", "agua", "water", "tank"],
        metrics: &["water_level", "water_depth"],
        types: &["tuya_sensor"],
    },
    Topic {
        key: "printer",
        words: &["impressora", "impressao", "imprimindo", "printer", "printing", "print", "impressao 3d"],
        metrics: &["printer_state", "print_progress", "print_remaining_min", "nozzle_temp"],
        types: &["bambu_printer"],
    },
    Topic {
        key: "weather",
        words: &["tempo", "clima", "chuva", "chover", "chovendo", "previsao", "weather", "rain", "raining", "forecast", "la fora", "outside", "nuvens", "clouds"],
        metrics: &["temperature", "rain_prob_next_6h", "cloud_cover", "rain_prob_tomorrow"],
        types: &["virtual"],
    },
    Topic {
        key: "battery",
        words: &["bateria", "baterias", "battery", "batteries", "soc", "banco de baterias", "carga da bateria"],
        metrics: &["battery_soc", "battery_power", "battery_voltage"],
        types: &["felicity_inverter", "lifepo4_battery", "ecoflow_delta"],
    },
    Topic {
        key: "solar",
        words: &["solar", "sol", "painel", "paineis", "placa", "placas", "pv", "fotovoltaico", "gerando", "geracao", "producao", "produzindo", "generating", "generation", "production", "producing", "panels"],
        metrics: &["pv_power", "generation_today_wh"],
        types: &["felicity_inverter", "srne_controller"],
    },
    Topic {
        key: "consumption",
        words: &["consumo", "consumindo", "gastando", "gasto", "carga da casa", "consumption", "consuming", "using", "usage", "load"],
        metrics: &["ac_output_power", "load_percent"],
        types: &["felicity_inverter"],
    },
    Topic {
        key: "grid",
        words: &["rede", "concessionaria", "grid", "utility", "energia da rua", "enel", "cemig", "copel"],
        metrics: &["grid_input_power", "grid_voltage"],
        types: &["felicity_inverter"],
    },
    Topic { key: "ac", words: &["ar condicionado", "ar", "ac", "aircon", "air conditioner", "climatizacao"], metrics: &["ac_power", "ac_room_temp", "ac_set_temp", "ac_mode"], types: &["tcl_ac"] },
];

pub fn topic(key: &str) -> Option<&'static Topic> {
    TOPICS.iter().find(|t| t.key == key)
}

pub fn find_topic(folded: &str) -> Option<&'static Topic> {
    TOPICS.iter().find(|t| t.words.iter().any(|w| has_phrase(folded, w)))
}

/// Page words, most specific first.
pub const PAGES: &[(&str, &[&str])] = &[
    ("freira", &["conversa com o freira", "chat do freira", "freira chat", "assistente", "assistant"]),
    ("sisteminha-dash", &["painel do sisteminha", "dashboard do sisteminha", "sisteminha dashboard"]),
    ("sisteminha-cal", &["calendario do sisteminha", "sisteminha calendar", "calendario", "calendar", "agenda"]),
    ("sisteminha3d", &["mundo do sisteminha", "sisteminha world", "sisteminha 3d", "fazenda 3d", "farm 3d"]),
    ("sisteminha", &["sisteminha", "fazenda", "farm", "planejador da fazenda"]),
    ("planner", &["planejador solar", "solar planner", "planejador", "planner", "analise solar"]),
    ("house3d", &["casa 3d", "3d house", "casa em 3d"]),
    ("energy3d", &["energia 3d", "3d energy"]),
    ("devicemap", &["mapa de dispositivos", "device map", "mapa"]),
    ("floorplan", &["planta baixa", "planta da casa", "floor plan", "floorplan", "planta"]),
    ("central", &["painel central", "central dashboard", "central"]),
    ("cameras", &["cameras", "camera", "cams", "videos", "cftv"]),
    ("rules", &["regras", "automacoes", "automacao", "rules", "automation", "automations"]),
    ("settings", &["configuracoes", "configuracao", "ajustes", "settings", "preferencias", "preferences"]),
    ("library", &["biblioteca", "manuais", "manual", "library", "manuals", "offgrid library"]),
    ("devices", &["dispositivos", "aparelhos", "devices", "equipamentos"]),
    ("events", &["eventos", "registro", "log", "events", "activity", "atividade", "historico de eventos"]),
    ("rentals", &["alugueis", "aluguel", "rentals", "imoveis", "rental"]),
    ("dashboard", &["dashboard", "graficos", "charts", "visao geral", "overview"]),
    ("energyflow", &["fluxo de energia", "energy flow", "inicio", "home", "tela inicial", "pagina inicial", "energia", "energy"]),
];

pub fn find_page(folded: &str) -> Option<&'static str> {
    PAGES.iter().find(|(_, words)| words.iter().any(|w| has_phrase(folded, w))).map(|(p, _)| *p)
}

pub fn is_page(p: &str) -> bool {
    PAGES.iter().any(|(k, _)| *k == p)
}

/* ── appliances ─────────────────────────────────────────────────────── */

pub struct Appliance {
    pub key: &'static str,
    pub watts: f64,
    pub pt: &'static str,
    pub en: &'static str,
    pub words: &'static [&'static str],
}

pub const APPLIANCES: &[Appliance] = &[
    Appliance { key: "washing_machine", watts: 500.0, pt: "máquina de lavar", en: "washing machine", words: &["maquina de lavar roupa", "maquina de lavar", "lavadora", "lava roupa", "lavar roupa", "lavar a roupa", "washing machine", "washer", "laundry"] },
    Appliance { key: "dryer", watts: 2500.0, pt: "secadora", en: "clothes dryer", words: &["secadora", "secar roupa", "secar a roupa", "clothes dryer", "tumble dryer", "dryer"] },
    Appliance { key: "dishwasher", watts: 1500.0, pt: "lava-louça", en: "dishwasher", words: &["lava loucas", "lava louca", "lavalouca", "dishwasher"] },
    Appliance { key: "shower", watts: 5500.0, pt: "chuveiro", en: "electric shower", words: &["chuveiro eletrico", "chuveiro", "banho quente", "electric shower", "hot shower", "shower"] },
    Appliance { key: "oven", watts: 2000.0, pt: "forno elétrico", en: "electric oven", words: &["forno eletrico", "forno", "oven"] },
    Appliance { key: "microwave", watts: 1200.0, pt: "micro-ondas", en: "microwave", words: &["microondas", "micro ondas", "microwave"] },
    Appliance { key: "iron", watts: 1200.0, pt: "ferro de passar", en: "iron", words: &["ferro de passar", "passar roupa", "ferro", "ironing", "iron"] },
    Appliance { key: "kettle", watts: 2000.0, pt: "chaleira elétrica", en: "kettle", words: &["chaleira", "kettle"] },
    Appliance { key: "heater", watts: 1500.0, pt: "aquecedor", en: "heater", words: &["aquecedor", "heater"] },
    Appliance { key: "vacuum", watts: 1000.0, pt: "aspirador", en: "vacuum cleaner", words: &["aspirador", "vacuum"] },
    Appliance { key: "ac", watts: 900.0, pt: "ar-condicionado", en: "air conditioner", words: &["ar condicionado", "air conditioner", "aircon", "ar", "ac"] },
    Appliance { key: "pump", watts: 400.0, pt: "bomba", en: "water pump", words: &["bomba d agua", "bomba dagua", "bomba", "water pump", "pump"] },
    Appliance { key: "car", watts: 2200.0, pt: "carregador do carro", en: "car charger", words: &["carregar o carro", "carro", "charge the car", "car", "ev"] },
    Appliance { key: "fridge", watts: 150.0, pt: "geladeira", en: "fridge", words: &["geladeira", "fridge", "refrigerator"] },
    Appliance { key: "freezer", watts: 120.0, pt: "freezer", en: "freezer", words: &["freezer", "congelador"] },
    Appliance { key: "tv", watts: 120.0, pt: "TV", en: "TV", words: &["televisao", "tv"] },
    Appliance { key: "printer", watts: 300.0, pt: "impressora 3D", en: "3D printer", words: &["impressora 3d", "impressora", "3d printer", "printer"] },
    Appliance { key: "computer", watts: 150.0, pt: "computador", en: "computer", words: &["computador", "notebook", "computer", "laptop"] },
];

/// Typical W per device type when the device has no power readings of its own.
pub fn type_watts(kind: &str) -> Option<f64> {
    match kind {
        "tcl_ac" => Some(900.0),
        "byd_car" => Some(2200.0),
        "bambu_printer" => Some(300.0),
        _ => None,
    }
}

pub fn find_appliance(text: &str) -> Option<&'static Appliance> {
    let f = fold(text);
    APPLIANCES.iter().find(|a| a.words.iter().any(|w| has_phrase(&f, w)))
}

pub fn appliance_by_key(key: &str) -> Option<&'static Appliance> {
    APPLIANCES.iter().find(|a| a.key == key)
}
