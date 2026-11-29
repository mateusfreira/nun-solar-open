//! Markdown → plain text. Replies are written as markdown for the dashboard chat;
//! speech (TTS + captions) and Telegram messages get plain text instead.

use std::sync::OnceLock;

use regex::Regex;

macro_rules! re {
    ($name:ident, $pat:expr) => {
        fn $name() -> &'static Regex {
            static R: OnceLock<Regex> = OnceLock::new();
            R.get_or_init(|| Regex::new($pat).expect("regex"))
        }
    };
}


re!(md_fence, r"```[\s\S]*?```");
re!(md_image, r"!\[[^\]]*\]\([^)]*\)");
re!(md_link, r"\[([^\]]+)\]\((?:https?://|/)[^)\s]*\)");
re!(md_url, r"<?https?://[^\s>)]+>?");
re!(md_marks, r"\*\*|__|`|~~");
re!(md_heading, r"(?m)^\s{0,3}#{1,6}\s*");
re!(md_quote, r"(?m)^\s*>\s?");
re!(md_emph_start, r"(?m)(^|[\s(])[*_]([^*_\s][^*_]*?)[*_]");

/// Single-char emphasis: JS uses a lookahead `(?=[\s).,!?:;]|$)` which the regex crate lacks.
fn strip_emphasis(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut last = 0;
    let mut pos = 0;
    while let Some(c) = md_emph_start().captures_at(s, pos) {
        let m = c.get(0).unwrap();
        let end = m.end();
        let next = s[end..].chars().next();
        let ok = match next {
            None => true,
            Some(ch) => ch.is_whitespace() || ").,!?:;".contains(ch) || ch == '\n',
        };
        if ok {
            out.push_str(&s[last..m.start()]);
            out.push_str(&c[1]);
            out.push_str(&c[2]);
            last = end;
            pos = end;
        } else {
            pos = m.start() + s[m.start()..].chars().next().map_or(1, char::len_utf8);
        }
        if pos > s.len() {
            break;
        }
    }
    out.push_str(&s[last..]);
    out
}

fn strip_inline(s: &str) -> String {
    let s = md_fence().replace_all(s, " ");
    let s = md_image().replace_all(&s, "");
    let s = md_link().replace_all(&s, "$1");
    let s = md_url().replace_all(&s, "");
    let s = md_marks().replace_all(&s, "");
    let s = strip_emphasis(&s);
    let s = md_heading().replace_all(&s, "");
    md_quote().replace_all(&s, "").into_owned()
}

re!(md_bullet, r"(?m)^\s*(?:[-*+•]|\d+[.)])\s+");
re!(md_table_sep, r"(?m)^\s*\|?(?:\s*:?-{3,}:?\s*\|)+\s*$");
re!(md_pipe, r"\s*\|\s*");
re!(md_newlines, r"[ \t]*\n+[ \t]*");
re!(md_spaces, r"\s{2,}");
re!(md_commas, r",(?:\s*,)+");
re!(md_space_punct, r"\s+([.,!?;:])");
re!(md_trim_commas, r"^[,\s]+|[,\s]+$");

/// Markdown → one line of plain text for speech and captions.
pub fn plain_text(s: &str) -> String {
    let s = strip_inline(s);
    let s = md_bullet().replace_all(&s, "");
    let s = md_table_sep().replace_all(&s, "");
    let s = md_pipe().replace_all(&s, ", ");
    let s = md_newlines().replace_all(&s, " ");
    let s = md_spaces().replace_all(&s, " ");
    let s = md_commas().replace_all(&s, ",");
    let s = md_space_punct().replace_all(&s, "$1");
    md_trim_commas().replace_all(&s, "").trim().to_string()
}

re!(md_row, r"(?m)^[ \t]*\|(.*)\|[ \t]*$");
re!(md_dash_item, r"(?m)^[ \t]*[-*+•][ \t]+");
re!(md_num_item, r"(?m)^[ \t]*(\d+)[.)][ \t]+");
re!(md_hspace, r"[ \t]{2,}");
re!(md_hspace_punct, r"[ \t]+([.,!?;:])");
re!(md_blank3, r"\n{3,}");

/// Markdown → plain text for a chat message: paragraphs and lists keep their line breaks.
pub fn plain_message(s: &str) -> String {
    let s = strip_inline(&s.replace("\r\n", "\n").replace('\r', "\n"));
    let s = md_table_sep().replace_all(&s, "");
    let s = md_row().replace_all(&s, |c: &regex::Captures| c[1].split('|').map(str::trim).filter(|x| !x.is_empty()).collect::<Vec<_>>().join(", "));
    let s = md_dash_item().replace_all(&s, "• ");
    let s = md_num_item().replace_all(&s, "$1. ");
    let s = s
        .split('\n')
        .map(|l| {
            let l = md_hspace().replace_all(l, " ");
            md_hspace_punct().replace_all(&l, "$1").trim().to_string()
        })
        .collect::<Vec<_>>()
        .join("\n");
    md_blank3().replace_all(&s, "\n\n").trim().to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn markdown_to_plain() {
        assert_eq!(plain_text("A bateria está em **77 %**.\n\n- solar 1,8 kW\n- veja o [manual](https://x.y/m.pdf)"), "A bateria está em 77 %. solar 1,8 kW veja o manual");
        let cases = [
            ("A bateria está em **77 %** e carregando.", "A bateria está em 77 % e carregando."),
            ("### Erro 18\nVeja o [manual Felicity](https://example.com/manual.pdf), p. 37.", "Erro 18\nVeja o manual Felicity, p. 37."),
            ("Resumo:\n\n- solar **1,8 kW**\n* consumo 940 W\n+ bateria 77 %", "Resumo:\n\n• solar 1,8 kW\n• consumo 940 W\n• bateria 77 %"),
            ("1. Desligue o inversor.\n2) Espere 5 min.", "1. Desligue o inversor.\n2. Espere 5 min."),
            ("Rode `restart` agora.\n```\ncode\n```\nDepois.", "Rode restart agora.\n\nDepois."),
            ("> Citação _importante_", "Citação importante"),
            ("| a | b |\n|---|---|\n| 1 | 2 |", "a, b\n\n1, 2"),
            ("Detalhes em https://example.com/x?y=1 ok.", "Detalhes em ok."),
            ("Valor 1.8 kW_total sem itálico", "Valor 1.8 kW_total sem itálico"),
            ("linha 1\n\n\n\nlinha 2", "linha 1\n\nlinha 2"),
        ];
        for (md, plain) in cases {
            assert_eq!(plain_message(md), plain, "{md:?}");
        }
    }
}
