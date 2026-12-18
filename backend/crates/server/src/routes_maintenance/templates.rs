//! Suggested recurring tasks, by Library category. A plain list that is easy
//! to change: add or edit a line. Keep the ids as they are, since a task
//! remembers the template it came from.

use serde::Serialize;

#[derive(Debug, Clone, Copy, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Template {
    pub id: &'static str,
    /// The Library categories (`routes_library::CATEGORIES`) the task suits.
    pub categories: &'static [&'static str],
    pub every_days: i64,
    pub title_en: &'static str,
    pub title_pt: &'static str,
}

pub const TEMPLATES: [Template; 7] = [
    Template {
        id: "panel-clean",
        categories: &["panel"],
        every_days: 90,
        title_en: "Clean the panels (water and a soft cloth, early morning or late afternoon)",
        title_pt: "Limpar os painéis (água e pano macio, de manhã cedo ou no fim da tarde)",
    },
    Template {
        id: "panel-inspect",
        categories: &["panel"],
        every_days: 180,
        title_en: "Check for cracks, built-up dirt and new shade (trees)",
        title_pt: "Conferir trincas, sujeira acumulada e sombras novas (árvores)",
    },
    Template {
        id: "inverter-dust",
        categories: &["inverter"],
        every_days: 180,
        title_en: "Clean the dust from the air inlets and check the fan",
        title_pt: "Limpar a poeira das entradas de ar e conferir a ventoinha",
    },
    Template {
        id: "terminals-tighten",
        categories: &["inverter", "battery", "charge_controller"],
        every_days: 180,
        title_en: "Retighten the terminals and check for signs of heating",
        title_pt: "Reapertar os terminais e conferir sinais de aquecimento",
    },
    Template {
        id: "battery-balance",
        categories: &["battery"],
        every_days: 365,
        title_en: "Check the cell balance and do a full charge",
        title_pt: "Conferir o balanceamento das células e fazer uma carga completa",
    },
    Template {
        id: "breaker-test",
        categories: &["breaker"],
        every_days: 365,
        title_en: "Test the breakers and surge protectors and check the grounding",
        title_pt: "Testar disjuntores e DPS e conferir o aterramento",
    },
    Template { id: "pump-check", categories: &["other"], every_days: 90, title_en: "Check for leaks and noise", title_pt: "Conferir vazamentos e ruído" },
];

/// The templates of a Library category, in the list's order. No category:
/// all of them. A category nothing is written for: none.
pub fn for_category(category: Option<&str>) -> Vec<Template> {
    TEMPLATES.iter().filter(|t| category.map_or(true, |c| t.categories.contains(&c))).copied().collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::routes_library::CATEGORIES;

    fn ids(category: Option<&str>) -> Vec<&'static str> {
        for_category(category).iter().map(|t| t.id).collect()
    }

    #[test]
    fn a_category_gets_its_templates_in_order() {
        assert_eq!(ids(Some("panel")), ["panel-clean", "panel-inspect"]);
        assert_eq!(ids(Some("battery")), ["terminals-tighten", "battery-balance"]);
        assert_eq!(ids(Some("inverter")), ["inverter-dust", "terminals-tighten"]);
        assert_eq!(ids(Some("charge_controller")), ["terminals-tighten"]);
        assert_eq!(ids(Some("breaker")), ["breaker-test"]);
        assert_eq!(ids(Some("other")), ["pump-check"]);
    }

    #[test]
    fn no_category_gets_all_seven_and_an_unknown_one_none() {
        assert_eq!(ids(None), ["panel-clean", "panel-inspect", "inverter-dust", "terminals-tighten", "battery-balance", "breaker-test", "pump-check"]);
        assert_eq!(ids(Some("toaster")), Vec::<&str>::new());
        assert_eq!(ids(Some("power_station")), Vec::<&str>::new(), "a Library category without suggestions yet");
    }

    #[test]
    fn the_list_is_well_formed() {
        let mut seen = std::collections::HashSet::new();
        for t in TEMPLATES {
            assert!(seen.insert(t.id), "{} is repeated", t.id);
            assert!((1..=3650).contains(&t.every_days), "{}", t.id);
            assert!(!t.title_en.is_empty() && !t.title_pt.is_empty() && t.title_en.chars().count() <= 200 && t.title_pt.chars().count() <= 200, "{}", t.id);
            assert!(!t.categories.is_empty() && t.categories.iter().all(|c| CATEGORIES.contains(c)), "{}", t.id);
        }
    }

    #[test]
    fn the_json_shape() {
        assert_eq!(
            serde_json::to_value(TEMPLATES[0]).unwrap(),
            serde_json::json!({
                "id": "panel-clean",
                "categories": ["panel"],
                "everyDays": 90,
                "titleEn": "Clean the panels (water and a soft cloth, early morning or late afternoon)",
                "titlePt": "Limpar os painéis (água e pano macio, de manhã cedo ou no fim da tarde)"
            })
        );
    }
}
