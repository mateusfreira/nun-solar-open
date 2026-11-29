//! Just enough XML for SOAP answers: elements by local name (namespace
//! prefixes ignored), attributes, text. Not a general parser.

#[derive(Debug, Clone, Copy)]
pub struct Elem<'a> {
    pub attrs: &'a str,
    pub inner: &'a str,
}

fn local(name: &str) -> &str {
    name.rsplit(':').next().unwrap_or(name)
}

/// Top-level (non-nested in each other) elements named `name` (local name, case-sensitive).
pub fn elements<'a>(xml: &'a str, name: &str) -> Vec<Elem<'a>> {
    let mut out = vec![];
    let mut i = 0;
    let b = xml.as_bytes();
    while let Some(off) = xml[i..].find('<') {
        let start = i + off;
        let mut j = start + 1;
        if j >= b.len() {
            break;
        }
        if matches!(b[j], b'/' | b'?' | b'!') {
            i = j;
            continue;
        }
        while j < b.len() && !b[j].is_ascii_whitespace() && b[j] != b'>' && b[j] != b'/' {
            j += 1;
        }
        let qname = &xml[start + 1..j];
        let Some(gt) = xml[j..].find('>').map(|g| g + j) else { break };
        if local(qname) != name {
            i = j;
            continue;
        }
        let self_closing = gt > 0 && b[gt - 1] == b'/';
        let attrs = xml[j..if self_closing { gt - 1 } else { gt }].trim();
        if self_closing {
            out.push(Elem { attrs, inner: "" });
            i = gt + 1;
            continue;
        }
        // matching close tag of the same qualified name, counting nesting
        let open_pat = format!("<{qname}");
        let close_pat = format!("</{qname}");
        let mut depth = 1;
        let mut k = gt + 1;
        let mut end = None;
        while depth > 0 {
            let next_open = xml[k..].find(&open_pat).map(|p| p + k);
            let Some(next_close) = xml[k..].find(&close_pat).map(|p| p + k) else { break };
            match next_open {
                Some(o) if o < next_close => {
                    let after = b.get(o + open_pat.len()).copied().unwrap_or(b' ');
                    if after.is_ascii_whitespace() || after == b'>' {
                        // self-closing nested tags don't count
                        let ngt = xml[o..].find('>').map(|g| g + o).unwrap_or(o);
                        if b[ngt - 1] != b'/' {
                            depth += 1;
                        }
                    }
                    k = o + open_pat.len();
                }
                _ => {
                    depth -= 1;
                    if depth == 0 {
                        end = Some(next_close);
                    }
                    k = next_close + close_pat.len();
                }
            }
        }
        let Some(end) = end else { break };
        out.push(Elem { attrs, inner: &xml[gt + 1..end] });
        i = xml[end..].find('>').map_or(xml.len(), |g| g + end + 1);
    }
    out
}

pub fn first<'a>(xml: &'a str, name: &str) -> Option<Elem<'a>> {
    elements(xml, name).into_iter().next()
}

/// Text of the first element named `name`, entities decoded, trimmed.
pub fn text(xml: &str, name: &str) -> Option<String> {
    first(xml, name).map(|e| unescape(strip_tags(e.inner).trim()))
}

fn strip_tags(s: &str) -> &str {
    // text-only elements: return as is (a CDATA-free SOAP answer)
    s
}

/// An attribute value (local name match, so `wsa:Name` matches `Name`).
pub fn attr(attrs: &str, name: &str) -> Option<String> {
    let b = attrs.as_bytes();
    let mut i = 0;
    while i < b.len() {
        while i < b.len() && b[i].is_ascii_whitespace() {
            i += 1;
        }
        let ks = i;
        while i < b.len() && b[i] != b'=' && !b[i].is_ascii_whitespace() {
            i += 1;
        }
        let key = &attrs[ks..i];
        while i < b.len() && b[i].is_ascii_whitespace() {
            i += 1;
        }
        if i >= b.len() || b[i] != b'=' {
            i += 1;
            continue;
        }
        i += 1;
        while i < b.len() && b[i].is_ascii_whitespace() {
            i += 1;
        }
        if i >= b.len() {
            break;
        }
        let q = b[i];
        let (vs, ve) = if q == b'"' || q == b'\'' {
            let vs = i + 1;
            let ve = attrs[vs..].find(q as char).map_or(attrs.len(), |p| p + vs);
            i = ve + 1;
            (vs, ve)
        } else {
            let vs = i;
            while i < b.len() && !b[i].is_ascii_whitespace() {
                i += 1;
            }
            (vs, i)
        };
        if local(key) == name {
            return Some(unescape(&attrs[vs..ve]));
        }
    }
    None
}

pub fn unescape(s: &str) -> String {
    s.replace("&lt;", "<").replace("&gt;", ">").replace("&quot;", "\"").replace("&apos;", "'").replace("&amp;", "&")
}

pub fn escape(s: &str) -> String {
    s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;").replace('"', "&quot;").replace('\'', "&apos;")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn finds_elements_by_local_name_with_nesting() {
        let x = r#"<a:Root><b:Item token="t1"><b:Item token="in"/><c:V>1</c:V></b:Item><b:Item token='t2'>x &amp; y</b:Item></a:Root>"#;
        let items = elements(x, "Item");
        assert_eq!(items.len(), 2);
        assert_eq!(attr(items[0].attrs, "token").as_deref(), Some("t1"));
        assert_eq!(attr(items[1].attrs, "token").as_deref(), Some("t2"));
        assert_eq!(text(items[0].inner, "V").as_deref(), Some("1"));
        assert_eq!(text(x, "V").as_deref(), Some("1"));
        assert_eq!(unescape(items[1].inner), "x & y");
    }
}
