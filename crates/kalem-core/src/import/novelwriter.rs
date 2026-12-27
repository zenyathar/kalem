// novelWriter project folders (nwProject.nwx + content/<handle>.nwd).
// The source is read-only. The shared importer writes a new Kalem project.
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use roxmltree::{Document, Node};
use serde_json::{Value, json};

use super::{Item, Plan, Progress, read_capped, through_link};
use crate::fs::{ProjectFs, io_err};
use crate::model::{ImportIssueKind, ImportStage};
use crate::project::format::{DEFAULT_STATUSES, Front, TagEntry};
use crate::{Error, Result};

const XML: &str = "nwProject.nwx";
const CONTENT: &str = "content";
const MAX_XML: u64 = 20 * 1024 * 1024;
const MAX_TEXT: u64 = 10 * 1024 * 1024;
const MAX_PROJECT_TEXT: u64 = 250 * 1024 * 1024;
const MAX_DEPTH: usize = 128;

fn invalid(path: &Path, message: impl Into<String>) -> Error {
    Error::Format {
        path: path.to_path_buf(),
        message: message.into(),
    }
}

fn child<'a, 'input>(node: Node<'a, 'input>, tag: &str) -> Option<Node<'a, 'input>> {
    node.children().find(|n| n.has_tag_name(tag))
}

fn safe_handle(handle: &str) -> bool {
    !handle.is_empty() && handle.len() <= 64 && handle.bytes().all(|c| c.is_ascii_alphanumeric())
}

pub fn find_project(fs: &dyn ProjectFs, source: &Path) -> Result<PathBuf> {
    let path = source.join(XML);
    let valid = fs
        .stat(&path)
        .map_err(|e| io_err(&path, e))?
        .is_some_and(|e| e.is_file)
        && !through_link(fs, source, &[XML])
        && fs
            .stat(&source.join(CONTENT))
            .map_err(|e| io_err(source, e))?
            .is_some_and(|e| e.is_dir)
        && !through_link(fs, source, &[CONTENT]);
    if !valid {
        return Err(super::refused("not_novelwriter"));
    }
    Ok(path)
}

#[derive(Debug)]
struct Entry {
    handle: String,
    parent: Option<String>,
    order: u32,
    kind: String,
    class: String,
    layout: String,
    title: String,
    status: Option<String>,
    importance: Option<String>,
    active: bool,
}

impl Entry {
    fn from_xml(node: Node, path: &Path) -> Result<Self> {
        let handle = node.attribute("handle").unwrap_or("");
        if !safe_handle(handle) {
            return Err(invalid(path, "invalid novelWriter item handle"));
        }
        let name = child(node, "name").ok_or_else(|| invalid(path, "item without a name"))?;
        let title = name.text().unwrap_or("").trim();
        let kind = node.attribute("type").unwrap_or("");
        if !matches!(kind, "ROOT" | "FOLDER" | "FILE") {
            return Err(invalid(
                path,
                format!("unknown novelWriter item type {kind:?}"),
            ));
        }
        let parent = node
            .attribute("parent")
            .filter(|p| !matches!(*p, "" | "None"));
        if parent.is_none() != (kind == "ROOT") {
            return Err(invalid(
                path,
                "non-root item without a parent, or nested root",
            ));
        }
        Ok(Self {
            handle: handle.into(),
            parent: parent.map(str::to_string),
            order: node
                .attribute("order")
                .unwrap_or("0")
                .parse()
                .map_err(|_| invalid(path, "invalid novelWriter item order"))?,
            kind: kind.into(),
            class: node.attribute("class").unwrap_or("").into(),
            layout: node.attribute("layout").unwrap_or("").into(),
            title: if title.is_empty() { handle } else { title }.into(),
            status: name.attribute("status").map(str::to_string),
            importance: name.attribute("import").map(str::to_string),
            active: !matches!(name.attribute("active"), Some("no" | "false" | "0")),
        })
    }
}

type Groups = HashMap<Option<String>, Vec<usize>>;

fn grouped(entries: &[Entry], path: &Path) -> Result<Groups> {
    let mut handles = HashSet::new();
    for e in entries {
        if !handles.insert(e.handle.as_str()) {
            return Err(invalid(path, "duplicate novelWriter item handle"));
        }
    }
    let mut groups = Groups::new();
    for (i, e) in entries.iter().enumerate() {
        if e.parent.as_deref().is_some_and(|p| !handles.contains(p)) {
            return Err(invalid(path, "novelWriter item has a missing parent"));
        }
        groups.entry(e.parent.clone()).or_default().push(i);
    }
    for kids in groups.values_mut() {
        // Stable sort preserves XML order if order numbers tie.
        kids.sort_by_key(|&i| entries[i].order);
    }
    // Validate the entire graph, even components disconnected from the roots.
    let mut seen = HashSet::new();
    let mut stack: Vec<(usize, usize)> = groups
        .get(&None)
        .into_iter()
        .flatten()
        .map(|&i| (i, 0))
        .collect();
    while let Some((i, depth)) = stack.pop() {
        if depth > MAX_DEPTH || !seen.insert(i) {
            return Err(invalid(
                path,
                "novelWriter hierarchy is cyclic or nested too deeply",
            ));
        }
        if let Some(kids) = groups.get(&Some(entries[i].handle.clone())) {
            stack.extend(kids.iter().map(|&j| (j, depth + 1)));
        }
    }
    if seen.len() != entries.len() {
        return Err(invalid(
            path,
            "novelWriter hierarchy has unreachable or cyclic items",
        ));
    }
    Ok(groups)
}

fn definitions(root: Node, kind: &str) -> Vec<(String, String)> {
    child(root, "settings")
        .and_then(|n| child(n, kind))
        .into_iter()
        .flat_map(|n| n.children().filter(|n| n.has_tag_name("entry")))
        .filter_map(|n| {
            Some((
                n.attribute("key")?.to_string(),
                n.text()?.trim().to_string(),
            ))
        })
        .filter(|(k, t)| safe_handle(k) && !t.is_empty())
        .collect()
}

fn tag_id(key: &str) -> String {
    format!("nw-{key}")
}

fn status_entries(defs: &[(String, String)]) -> Vec<TagEntry> {
    let mut result: Vec<_> = DEFAULT_STATUSES
        .iter()
        .map(|s| TagEntry::Id((*s).into()))
        .collect();
    let mut seen = HashSet::new();
    for (key, title) in defs {
        if seen.insert(key) {
            result.push(TagEntry::Def {
                id: tag_id(key),
                name: Some(title.clone()),
                color: None,
                extra: Default::default(),
            });
        }
    }
    result
}

pub fn read(fs: &dyn ProjectFs, source: &Path, path: &Path, progress: Progress) -> Result<Plan> {
    let raw = read_capped(fs, path, MAX_XML)
        .map_err(|e| io_err(path, e))?
        .ok_or_else(|| invalid(path, "nwProject.nwx is too large"))?;
    let text = std::str::from_utf8(&raw).map_err(|e| invalid(path, format!("not UTF-8: {e}")))?;
    let text = text.trim_start_matches('\u{feff}');
    if !super::scrivener::check_xml_depth(text, MAX_DEPTH) {
        return Err(invalid(path, "XML nested too deeply in nwProject.nwx"));
    }
    let doc = Document::parse(text).map_err(|e| invalid(path, format!("not XML: {e}")))?;
    let root = doc.root_element();
    if !root.has_tag_name("novelWriterXML") {
        return Err(invalid(path, "not a novelWriter project XML"));
    }
    let content =
        child(root, "content").ok_or_else(|| invalid(path, "no content in nwProject.nwx"))?;
    let entries: Vec<_> = content
        .children()
        .filter(|n| n.has_tag_name("item"))
        .map(|n| Entry::from_xml(n, path))
        .collect::<Result<_>>()?;
    let groups = grouped(&entries, path)?;
    let statuses = definitions(root, "status");
    let importance = definitions(root, "importance").into_iter().collect();
    let total = entries.len() as u32;
    let mut cx = Context {
        fs,
        source,
        entries,
        groups,
        importance,
        statuses: statuses.iter().cloned().collect(),
        plan: Plan {
            statuses: Some(status_entries(&statuses)),
            ..Default::default()
        },
        done: 0,
        total,
        input_bytes: 0,
        progress,
    };
    cx.tick(false);
    let roots = cx.groups.get(&None).cloned().unwrap_or_default();
    let novels = roots
        .iter()
        .filter(|&&i| cx.entries[i].class == "NOVEL")
        .count();
    for i in roots {
        let class = cx.entries[i].class.clone();
        let item = cx.item(i, class != "NOVEL")?;
        match class.as_str() {
            "TRASH" => cx.plan.trash.extend(item.children),
            "NOVEL" if novels == 1 => cx.plan.manuscript.extend(item.children),
            _ => cx.plan.manuscript.push(item),
        }
    }
    Ok(cx.plan)
}

struct Context<'a, 'p> {
    fs: &'a dyn ProjectFs,
    source: &'a Path,
    entries: Vec<Entry>,
    groups: Groups,
    statuses: HashMap<String, String>,
    importance: HashMap<String, String>,
    plan: Plan,
    done: u32,
    total: u32,
    input_bytes: u64,
    progress: Progress<'p>,
}

impl Context<'_, '_> {
    fn tick(&mut self, advance: bool) {
        self.done += u32::from(advance);
        (self.progress)(ImportStage::Reading, self.done, self.total);
    }

    fn item(&mut self, i: usize, excluded: bool) -> Result<Item> {
        self.tick(true);
        let e = &self.entries[i];
        let title = e.title.clone();
        let handle = e.handle.clone();
        let is_file = e.kind == "FILE";
        let excluded = excluded || !e.active || e.layout == "NOTE";
        let mut front = Front::default();
        if excluded {
            front.extra.insert("compile".into(), Value::Bool(false));
        }
        if let Some(key) = &e.status {
            if self.statuses.contains_key(key) {
                front.status = Some(tag_id(key));
            } else {
                front.extra.insert("novelwriter_status".into(), json!(key));
            }
        }
        if let Some(key) = &e.importance {
            front.extra.insert(
                "novelwriter_importance".into(),
                json!(self.importance.get(key).unwrap_or(key)),
            );
        }
        front
            .extra
            .insert("novelwriter_handle".into(), json!(handle));
        front
            .extra
            .insert("novelwriter_class".into(), json!(e.class));
        let kids = self
            .groups
            .get(&Some(handle.clone()))
            .cloned()
            .unwrap_or_default();
        let body = if is_file {
            let raw = self.text(&handle, &title)?;
            let (body, unsupported) = convert(&raw, &title, &mut front);
            if unsupported {
                self.plan.issue(
                    ImportIssueKind::Unsupported,
                    &title,
                    Some("novelWriter-only formatting kept as text; review the scene".into()),
                );
            }
            body
        } else {
            String::new()
        };

        // Chapter files with descendants become folders; the first child carries
        // their own prose, when present. Synopsis stays on the folder.
        if is_file && kids.is_empty() {
            return Ok(Item::doc(&title, front, body));
        }
        let mut children = Vec::new();
        if is_file && !body.trim().is_empty() {
            self.plan
                .issue(ImportIssueKind::TextWithChildren, &title, None);
            let mut scene = front.clone();
            scene.synopsis = None;
            scene.extra.remove("novelwriter_handle");
            children.push(Item::doc(&format!("{title} — text"), scene, body));
        }
        for j in kids {
            children.push(self.item(j, excluded)?);
        }
        Ok(Item::folder(&title, front, children))
    }

    fn text(&mut self, handle: &str, title: &str) -> Result<String> {
        let file = format!("{handle}.nwd");
        let path = self.source.join(CONTENT).join(&file);
        if through_link(self.fs, self.source, &[CONTENT, &file]) {
            self.plan.issue(
                ImportIssueKind::Unreadable,
                title,
                Some("missing or linked .nwd file".into()),
            );
            return Ok(String::new());
        }
        let raw = match read_capped(self.fs, &path, MAX_TEXT) {
            Ok(Some(raw)) => raw,
            Ok(None) => {
                self.plan
                    .issue(ImportIssueKind::TooLarge, title, Some(file));
                return Ok(String::new());
            }
            Err(e) => {
                self.plan
                    .issue(ImportIssueKind::Unreadable, title, Some(e.to_string()));
                return Ok(String::new());
            }
        };
        self.input_bytes += raw.len() as u64;
        if self.input_bytes > MAX_PROJECT_TEXT {
            return Err(invalid(&path, "novelWriter project text is too large"));
        }
        match String::from_utf8(raw) {
            Ok(s) => Ok(s),
            Err(e) => {
                self.plan.issue(
                    ImportIssueKind::Encoding,
                    title,
                    Some("invalid UTF-8; replacement characters inserted".into()),
                );
                Ok(String::from_utf8_lossy(e.as_bytes()).into_owned())
            }
        }
    }
}

fn convert(raw: &str, title: &str, front: &mut Front) -> (String, bool) {
    let text = raw
        .trim_start_matches('\u{feff}')
        .replace("\r\n", "\n")
        .replace('\r', "\n");
    let mut out = Vec::new();
    let mut synopsis = Vec::new();
    let mut shorts = Vec::new();
    let mut directives = Vec::new();
    let mut first_heading = true;
    let mut unsupported = false;
    for line in text.lines().skip_while(|line| line.starts_with("%%~")) {
        let trimmed = line.trim();
        if let Some(rest) = trimmed.strip_prefix('%') {
            if let Some((key, value)) = rest.split_once(':') {
                if key.trim().eq_ignore_ascii_case("synopsis") {
                    synopsis.push(value.trim().to_string());
                    continue;
                }
                if key.trim().eq_ignore_ascii_case("short") {
                    shorts.push(value.trim().to_string());
                    continue;
                }
            }
            // CriticMarkup comments are ignored by Kalem's clean compile.
            if !rest.contains("<<}") {
                out.push(format!("{{>>{}<<}}", rest.trim()));
            } else {
                directives.push(line.to_string());
                unsupported = true;
            }
            continue;
        }
        if let Some((key, values)) = trimmed.strip_prefix('@').and_then(|s| s.split_once(':')) {
            if !key.is_empty() && key.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_') {
                directives.push(line.to_string());
                for value in values.split(',').map(str::trim).filter(|s| !s.is_empty()) {
                    if !front.keywords.iter().any(|k| k == value) {
                        front.keywords.push(value.to_string());
                    }
                }
                continue;
            }
        }
        if trimmed.starts_with('#') {
            let n = trimmed.bytes().take_while(|&b| b == b'#').count();
            if let Some(heading) = trimmed[n..].trim_start_matches('!').strip_prefix(' ') {
                if first_heading && heading.trim() == title {
                    first_heading = false;
                    continue;
                }
                first_heading = false;
                out.push(format!("{} {}", "#".repeat(n), heading));
                continue;
            }
        }
        let mut line = line.to_string();
        for (start, end, marker) in [
            ("[b]", "[/b]", "**"),
            ("[i]", "[/i]", "*"),
            ("[s]", "[/s]", "~~"),
        ] {
            if line.contains(start) && line.contains(end) {
                line = line.replace(start, marker).replace(end, marker);
            }
        }
        line = line.replace("[br]", "  \n");
        if [
            "[u]", "[m]", "[sup]", "[sub]", "[vspace", "[field:", ">>", " <<",
        ]
        .iter()
        .any(|s| line.contains(s))
        {
            unsupported = true;
        }
        out.push(line);
    }
    if synopsis.is_empty() {
        synopsis.clone_from(&shorts);
    }
    if !synopsis.is_empty() {
        front.synopsis = Some(synopsis.join("\n"));
    }
    if !shorts.is_empty() {
        front
            .extra
            .insert("novelwriter_short".into(), json!(shorts));
    }
    if !directives.is_empty() {
        front
            .extra
            .insert("novelwriter_directives".into(), json!(directives));
    }
    (out.join("\n").trim_matches('\n').to_string(), unsupported)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn convert_unicode_and_metadata() {
        let mut f = Front::default();
        let (body, unsupported) = convert(
            "%%~name: Тест\r\n## Тест\r\n\r\n%Synopsis: Сводка\r\n@tag: Русский\r\n@char: А, Б\r\n% Заметка\r\n\r\n[b]Текст[/b]. [i]Курсив[/i][br]Строка.\r\n",
            "Тест",
            &mut f,
        );
        assert_eq!(f.synopsis.as_deref(), Some("Сводка"));
        assert_eq!(f.keywords, ["Русский", "А", "Б"]);
        assert_eq!(body, "{>>Заметка<<}\n\n**Текст**. *Курсив*  \nСтрока.");
        assert!(!unsupported);
    }
}
