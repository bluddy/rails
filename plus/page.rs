use super::*;
const TABS: [&str; 7] = [
    "Cargo", "Trains", "Engines", "Keys", "Rivals", "Goals", "Manual",
];
#[derive(Clone, Copy, PartialEq)]
pub enum Action {
    Dock,
    Size(i32),
    Tab(usize),
    Topic(usize),
    Index,
    Prev,
    Next,
    Search,
    Clear,
    Find(i32),
    Scroll(i32),
    Bar(i32, i32),
    Follow,
}
#[derive(Default)]
struct Topic {
    tag: String,
    title: String,
    folio: String,
    lines: Vec<String>,
}
pub struct Page {
    pub size: i32,
    pub tab: usize,
    pub follow: bool,
    pub topic: usize,
    pub scroll: [i32; 8],
    context: String,
    automatic: bool,
    folio: String,
    topics: Vec<Topic>,
    contents: bool,
    query: String,
    editing: bool,
    limit: i32,
    view: i32,
    match_line: Option<usize>,
    seek: bool,
}
fn load(path: &Path) -> Vec<Topic> {
    let mut list = Vec::new();
    let mut t = Topic::default();
    let mut folio = String::new();
    let raw = fs::read_to_string(path).unwrap_or_default();
    for line in raw.trim_start_matches('\u{feff}').lines() {
        if let Some(title) = line.strip_prefix("# ") {
            if !t.title.is_empty() {
                list.push(t);
            }
            let (title, tag) = title
                .rsplit_once(" [")
                .and_then(|(a, b)| b.strip_suffix(']').map(|tag| (a, tag)))
                .unwrap_or((title, ""));
            t = Topic {
                tag: tag.to_ascii_lowercase(),
                title: title.to_owned(),
                folio: folio.clone(),
                ..Default::default()
            };
        } else if let Some(page) = line.strip_prefix("@ ") {
            if page != folio && !t.lines.is_empty() {
                t.lines.push(format!("@ {page}"));
            }
            folio = page.to_owned();
            if t.lines.is_empty() {
                t.folio = folio.clone();
            }
        } else if !line.trim().is_empty() {
            if t.title.is_empty() {
                t.title = "Manual".into();
            }
            let join = t.lines.last().is_some_and(|s| {
                !s.contains('\t')
                    && !s.starts_with("@ ")
                    && !s.ends_with(['.', ':', '!', '?', '"', ')'])
                    && s.len() > 34
            });
            if join && !line.contains('\t') && !line.starts_with("- ") {
                let last = t.lines.last_mut().unwrap();
                last.push(' ');
                last.push_str(line.trim());
            } else {
                t.lines.push(line.to_owned());
            }
        }
    }
    if !t.title.is_empty() {
        list.push(t);
    }
    for t in &mut list {
        if t.lines.last().is_some_and(|l| l.starts_with("@ ")) {
            t.lines.pop();
        }
        let title = t
            .title
            .trim_start_matches(|c: char| c.is_ascii_digit() || c == '.' || c == ' ');
        let normalize = |s: &str| {
            s.chars()
                .filter(|c| c.is_alphanumeric())
                .collect::<String>()
                .to_lowercase()
        };
        if t.lines
            .first()
            .is_some_and(|l| normalize(l) == normalize(title))
        {
            t.lines.remove(0);
        }
    }
    for i in (0..list.len().saturating_sub(1)).rev() {
        if list[i].lines.is_empty() {
            list[i].lines = list[i + 1].lines.clone();
        }
    }
    if list.is_empty() {
        maker_notes()
    } else {
        list
    }
}

// Use the project's own writing when there is no local book. Follow uses
// the same topic tags as player-supplied headings, independent of order.
fn maker_notes() -> Vec<Topic> {
    let readme = include_str!("../README.md");
    let notes = include_str!("../docs/notes.txt");
    let features = include_str!("../docs/FEATURES.md");
    let mut topics = Vec::new();
    for (tag, title, keywords) in [
        ("setup", "What’s different in Rails?", &[][..]),
        (
            "maps",
            "Reading the map",
            &["map", "display", "resource"][..],
        ),
        (
            "track",
            "Building track and bridges",
            &["track", "bridge"][..],
        ),
        (
            "stations",
            "Stations and freight",
            &["station", "deliveries", "industry"][..],
        ),
        (
            "trains",
            "Trains and orders",
            &["train", "route", "delivery"][..],
        ),
        (
            "reports",
            "Reports and income",
            &["income", "report", "balance", "statement"][..],
        ),
        (
            "markets",
            "Railroad competition",
            &["stock", "opponent", "ai ", "rate war", "economic"][..],
        ),
        (
            "career",
            "Retirement",
            &["retirement", "record", "game limit"][..],
        ),
    ] {
        let mut lines = Vec::new();
        for line in readme.lines().filter_map(|l| l.strip_prefix("- **")) {
            if tag == "setup"
                || (tag == "track"
                    && (line.starts_with("Controls") || line.starts_with("Improved track")))
                || (tag == "career" && line.starts_with("100-year"))
                || (tag == "maps" && line.starts_with("Controls"))
                || (tag == "stations" && line.starts_with("Higher station"))
            {
                lines.push(line.replace("**", "").replace('`', ""));
            }
        }
        if tag == "reports" || tag == "track" {
            let section = if tag == "reports" {
                "- Coding modifications:"
            } else {
                "- Fixes/Alterations:"
            };
            if let Some((_, text)) = notes.split_once(section) {
                lines.extend(
                    text.lines()
                        .skip(1)
                        .take_while(|l| !l.trim().is_empty())
                        .map(|l| l.trim().trim_start_matches("- ").to_owned()),
                );
            }
        }
        if !keywords.is_empty() {
            lines.extend(
                features
                    .lines()
                    .filter_map(|l| l.strip_prefix("- [x] "))
                    .filter(|s| keywords.iter().any(|k| s.to_lowercase().contains(k)))
                    .map(|s| format!("• {s}")),
            );
        }
        topics.push(Topic {
            title: title.into(),
            tag: tag.into(),
            folio: "Rails notes".into(),
            lines,
        });
    }
    topics
}

impl Page {
    pub fn new(home: &Path, opts: &Value) -> Self {
        let topics = load(&home.join("manual.txt"));
        let topic = (opts["topic"].as_u64().unwrap_or(0) as usize).min(topics.len() - 1);
        let mut scroll = [0; 8];
        scroll[6] = opts["scroll"].as_i64().unwrap_or(0) as i32;
        Self {
            size: (opts["size"].as_i64().unwrap_or(19) as i32).clamp(16, 30),
            context: String::new(),
            automatic: false,
            folio: String::new(),
            tab: (opts["tab"].as_u64().unwrap_or(6) as usize).min(6),
            topic,
            scroll,
            topics,
            contents: false,
            query: String::new(),
            editing: false,
            limit: 0,
            view: 0,
            match_line: None,
            seek: false,
            follow: opts["follow"].as_bool().unwrap_or(true),
        }
    }
    pub fn update(&mut self, v: &Value) {
        if v["active"] != true {
            self.scroll[0] = 0;
        }
        let Some(reason) = v["reason"].as_str() else {
            return;
        };
        if !self.follow || self.context == reason {
            return;
        }
        self.context = reason.to_owned();
        self.automatic = false;
        if let Some(tag) = v["context"].as_str() {
            if let Some(i) = self.topics.iter().position(|t| t.tag == tag) {
                self.go(i);
                self.automatic = true;
            }
        }
    }
    fn slot(&self) -> usize {
        if self.tab == 6 && self.contents {
            7
        } else {
            self.tab
        }
    }
    fn go(&mut self, i: usize) {
        self.automatic = false;
        self.topic = i.min(self.topics.len() - 1);
        self.scroll[6] = 0;
        self.contents = false;
        self.match_line = None;
        self.seek = false;
    }
    fn find(&mut self, delta: i32) {
        let q = self.query.trim().to_lowercase();
        if q.is_empty() {
            return;
        }
        let mut found = Vec::new();
        for (i, t) in self.topics.iter().enumerate() {
            if t.title.to_lowercase().contains(&q) {
                found.push((i, 0));
            }
            for (j, l) in t.lines.iter().enumerate() {
                if l.to_lowercase().contains(&q) {
                    found.push((i, j + 1));
                }
            }
        }
        if found.is_empty() {
            self.match_line = Some(usize::MAX);
            return;
        }
        let prev = (self.topic, self.match_line.unwrap_or(0));
        let &(i, j) = if delta > 0 {
            found.iter().find(|p| **p > prev).unwrap_or(&found[0])
        } else {
            found
                .iter()
                .rev()
                .find(|p| **p < prev)
                .unwrap_or(found.last().unwrap())
        };
        self.go(i);
        self.match_line = Some(j);
        self.seek = true;
    }
    fn move_by(&mut self, step: i32) {
        let i = self.slot();
        self.scroll[i] = (self.scroll[i] + step).clamp(0, self.limit);
    }
    pub fn wheel(&mut self, delta: i32, dpi: i32) {
        self.move_by(delta * self.size * dpi / (120 * 24));
    }
    pub fn key(&mut self, ch: u32) {
        if !self.editing {
            return;
        }
        match ch {
            8 => {
                self.query.pop();
                self.match_line = None;
            }
            13 => self.find(1),
            27 => self.editing = false,
            _ => {
                if let Some(c) = char::from_u32(ch) {
                    if !c.is_control() && self.query.len() < 120 {
                        self.query.push(c);
                        self.match_line = None;
                    }
                }
            }
        }
    }
    pub fn action(&mut self, action: Option<Action>, data: &Value, _x: i32, y: i32) {
        self.editing = action == Some(Action::Search);
        match action {
            Some(Action::Size(d)) => self.size = (self.size + d).clamp(16, 30),
            Some(Action::Tab(i)) => {
                self.tab = i;
            }
            Some(Action::Index) => self.contents = !self.contents,
            Some(Action::Topic(i)) => self.go(i),
            Some(Action::Prev) => self.go(self.topic.saturating_sub(1)),
            Some(Action::Next) => self.go(self.topic + 1),
            Some(Action::Clear) => {
                self.query.clear();
                self.match_line = None;
                self.editing = true;
            }
            Some(Action::Find(d)) => self.find(d),
            Some(Action::Follow) => {
                self.follow = !self.follow;
                self.context.clear();
                self.update(data);
            }
            Some(Action::Scroll(sign)) => self.move_by(sign * self.view * 3 / 4),
            Some(Action::Bar(t, b)) => {
                let i = self.slot();
                self.scroll[i] = (((y - t) as i64 * self.limit as i64 / (b - t).max(1) as i64)
                    as i32)
                    .clamp(0, self.limit);
            }
            _ => (),
        }
    }
    pub fn draw(&mut self, c: &mut Canvas, data: &Value, dock: bool) {
        let dpi = c.dpi;
        let u = |x: i32| (x * dpi + 48) / 96;
        let w = c.w;
        let h = c.h;
        let m = u(24);
        let label = (self.size - 2).clamp(16, 20);
        c.fill(rect(0, 0, w, h), PAPER);
        c.fill(rect(0, 0, w, u(78)), NAVY);
        for i in 0..5 {
            let x = m + u(i * 7);
            c.fill(rect(x, u(26), x + u(3), u(52)), GOLD);
        }
        for y in [30, 45] {
            c.fill(rect(m - u(3), u(y), m + u(34), u(y + 3)), GOLD);
        }
        c.text(
            rect(m + u(50), 0, w - u(370), u(78)),
            "Rails   /   Plus Page",
            25,
            true,
            WHITE,
            DT_LEFT,
        );
        let edge = w - m;
        c.button(
            rect(edge - u(136), u(17), edge, u(61)),
            if dock { "Undock" } else { "Dock" },
            Action::Dock,
            NAVY,
            GOLD,
            label,
        );
        c.button(
            rect(edge - u(219), u(17), edge - u(159), u(61)),
            "A+",
            Action::Size(1),
            WHITE,
            0x304b61,
            20,
        );
        c.button(
            rect(edge - u(341), u(17), edge - u(281), u(61)),
            "A−",
            Action::Size(-1),
            WHITE,
            0x304b61,
            18,
        );
        c.text(
            rect(edge - u(281), 0, edge - u(219), u(78)),
            &self.size.to_string(),
            18,
            true,
            WHITE,
            DT_CENTER,
        );
        c.fill(rect(0, u(78), w, u(138)), WHITE);
        for (i, title) in TABS.iter().enumerate() {
            let a = w * i as i32 / 7;
            let b = w * (i as i32 + 1) / 7;
            let active = i == self.tab;
            c.button(
                rect(a, u(78), b, u(138)),
                title,
                Action::Tab(i),
                if active { TEAL } else { MUTED },
                if active { MINT } else { WHITE },
                label,
            );
            if active {
                c.fill(rect(a, u(134), b, u(138)), TEAL);
            }
        }
        let top = u(138);
        let mut y = top;
        if self.tab == 6 {
            y = self.controls(c, top);
        }
        let bottom = h - u(46);
        let slot = self.slot();
        let before = self.scroll[slot];
        self.view = (bottom - y).max(1);
        unsafe {
            SaveDC(c.dc);
            IntersectClipRect(c.dc, 0, y, w - u(21), bottom);
        }
        let total = if self.tab == 6 {
            self.manual(c, y, bottom)
        } else {
            reports::render(c, data, self.tab, y, self.scroll[slot], self.size)
        };
        unsafe {
            RestoreDC(c.dc, -1);
        }
        self.limit = (total - self.view).max(0);
        self.scroll[slot] = self.scroll[slot].clamp(0, self.limit);
        if self.scroll[slot] != before {
            c.hits.clear();
            self.draw(c, data, dock);
            return;
        }
        if self.limit > 0 {
            let track = rect(w - u(20), y + u(6), w - u(4), bottom - u(6));
            let thumb = (track.h() * self.view / total.max(1))
                .max(u(28))
                .min(track.h());
            let pos = track.t
                + ((track.h() - thumb) as i64 * self.scroll[slot] as i64 / self.limit as i64)
                    as i32;
            c.fill(track, LINE);
            c.fill(rect(track.l, pos, track.r, pos + thumb), TEAL);
            c.hits
                .push((track, Action::Bar(track.t + thumb / 2, track.b - thumb / 2)));
        }
        c.fill(rect(0, bottom, w, h), WHITE);
        c.fill(rect(0, bottom, w, bottom + u(1)), LINE);
        let status = if self.tab == 6 {
            format!(
                "{} of {} topics    •    {}",
                self.topic + 1,
                self.topics.len(),
                self.folio
            )
        } else if data["active"] == true {
            format!(
                "Live railroad    •    {}",
                data["date"].as_str().unwrap_or("")
            )
        } else {
            "No railroad started".into()
        };
        c.text(
            rect(m, bottom, w - u(276), h),
            &status,
            16,
            true,
            MUTED,
            DT_LEFT,
        );
        c.button(
            rect(w - u(259), bottom + u(4), w - u(143), h - u(4)),
            "Page up",
            Action::Scroll(-1),
            TEAL,
            MINT,
            16,
        );
        c.button(
            rect(w - u(135), bottom + u(4), w - u(20), h - u(4)),
            "Page down",
            Action::Scroll(1),
            TEAL,
            MINT,
            16,
        );
    }
    fn controls(&self, c: &mut Canvas, y: i32) -> i32 {
        let dpi = c.dpi;
        let u = |x: i32| x * dpi / 96;
        let w = c.w;
        let m = u(22);
        let a = y + u(16);
        let b = a + u(42);
        c.button(
            rect(m, a, m + u(138), b),
            if self.contents {
                "Back to text"
            } else {
                "Contents"
            },
            Action::Index,
            WHITE,
            TEAL,
            17,
        );
        c.button(
            rect(m + u(146), a, m + u(262), b),
            "Previous",
            Action::Prev,
            INK,
            LINE,
            17,
        );
        c.button(
            rect(m + u(270), a, m + u(352), b),
            "Next",
            Action::Next,
            INK,
            LINE,
            17,
        );
        let (caption, fg, bg) = if self.follow {
            ("Follow the game: on", WHITE, TEAL)
        } else {
            ("Follow the game: off", NAVY, LINE)
        };
        c.button(
            rect(w - u(245), a, w - m, b),
            caption,
            Action::Follow,
            fg,
            bg,
            17,
        );
        let a = b + u(10);
        let b = a + u(42);
        let r = rect(m, a, w - u(280), b);
        c.fill(r, if self.editing { TEAL } else { LINE });
        c.fill(rect(r.l + 2, r.t + 2, r.r - 2, r.b - 2), WHITE);
        let txt = if self.editing {
            format!("{}▏", self.query)
        } else if self.query.is_empty() {
            "Search the manual".into()
        } else {
            self.query.clone()
        };
        c.text(
            rect(r.l + u(12), r.t, r.r - u(8), r.b),
            &txt,
            17,
            false,
            if self.query.is_empty() { MUTED } else { INK },
            DT_LEFT,
        );
        c.hits.push((r, Action::Search));
        c.button(
            rect(w - u(272), a, w - u(209), b),
            "Clear",
            Action::Clear,
            MUTED,
            LINE,
            16,
        );
        c.button(
            rect(w - u(201), a, w - u(116), b),
            "Find ↑",
            Action::Find(-1),
            TEAL,
            MINT,
            16,
        );
        c.button(
            rect(w - u(108), a, w - m, b),
            "Find ↓",
            Action::Find(1),
            WHITE,
            TEAL,
            16,
        );
        let why;
        let sub = if self.match_line == Some(usize::MAX) {
            "No matches. Try a different word."
        } else if !self.follow {
            "Follow is off. Your place stays here as you play."
        } else if self.topics.iter().all(|t| t.tag.is_empty()) {
            "Add topic tags to your headings to use Follow."
        } else if self.contents || !self.automatic {
            "Your selection stays until the game screen changes."
        } else {
            why = format!("Following the game  ·  {}", self.context);
            &why
        };
        c.text(
            rect(m, b + u(3), w - m, b + u(42)),
            sub,
            16,
            true,
            MUTED,
            DT_LEFT,
        );
        b + u(42)
    }
    fn manual(&mut self, c: &mut Canvas, top: i32, bottom: i32) -> i32 {
        let dpi = c.dpi;
        let u = |x: i32| x * dpi / 96;
        let w = c.w;
        let start = top - self.scroll[self.slot()];
        let mut y = start;
        let body = self.size;
        let lh = u(body + 10);
        let left = u(40);
        let right = w - u(50);
        c.fill(rect(u(20), top, w - u(25), bottom), WHITE);
        if self.contents {
            self.folio = self.topics[self.topic].folio.clone();
            for (i, t) in self.topics.iter().enumerate() {
                let r = rect(u(20), y, w - u(25), y + lh + u(15));
                if r.b > top && r.t < bottom {
                    let chosen = i == self.topic;
                    let bold = t.title.chars().next().is_some_and(char::is_numeric);
                    c.fill(
                        r,
                        if chosen {
                            MINT
                        } else if bold {
                            NAVY
                        } else {
                            WHITE
                        },
                    );
                    c.text(
                        rect(left, y, right - u(120), r.b),
                        &t.title,
                        body,
                        bold || chosen,
                        if bold && !chosen { WHITE } else { INK },
                        DT_LEFT,
                    );
                    c.text(
                        rect(right - u(120), y, right, r.b),
                        &t.folio,
                        body.min(19),
                        true,
                        if bold && !chosen { GOLD } else { TEAL },
                        DT_RIGHT,
                    );
                    c.fill(rect(r.l, r.b - 1, r.r, r.b), LINE);
                    c.hits.push((
                        rect(r.l, r.t.max(top), r.r, r.b.min(bottom)),
                        Action::Topic(i),
                    ));
                }
                y = r.b;
            }
            return y - start;
        }
        let t = &self.topics[self.topic];
        self.folio = t.folio.clone();
        y += u(14);
        c.text(
            rect(left, y, right, y + u(38)),
            &t.folio,
            17,
            true,
            TEAL,
            DT_LEFT,
        );
        y += u(36);
        if self.match_line == Some(0) {
            c.fill(rect(left, y, right, y + lh + u(20)), 0xffedb6);
        }
        y = paragraph(c, left, right, y, &t.title, body + 9, true, NAVY);
        y += u(12);
        c.fill(rect(left, y, right, y + u(2)), LINE);
        y += u(14);
        for (j, line) in t.lines.iter().enumerate() {
            if self.match_line == Some(j + 1) {
                if self.seek {
                    self.scroll[6] = (y - start - u(45)).max(0);
                    self.seek = false;
                }
                c.fill(rect(left - u(8), y, right, y + lh), 0xffedb6);
            }
            if let Some(num) = line.strip_prefix("@ ") {
                if y <= top + u(45) {
                    self.folio = num.to_owned();
                }
                y += u(12);
                c.fill(rect(left, y, right, y + 1), LINE);
                c.text(
                    rect(left, y, right, y + u(42)),
                    num,
                    17,
                    true,
                    TEAL,
                    DT_LEFT,
                );
                y += u(44);
            } else if line.contains('\t') {
                let cells: Vec<_> = line.split('\t').collect();
                let n = (cells.len() - 1) as i32;
                let label = match n {
                    1 => (right - left) * 2 / 3,
                    2..=4 => (right - left) * 2 / 5,
                    _ => (right - left) / 4,
                };
                let cell = (right - left - label) / n;
                let fs = body;
                let mut lines = Vec::new();
                let mut count = 1;
                for (k, text) in cells.iter().enumerate() {
                    let k = k as i32;
                    let x = if k == 0 {
                        left
                    } else {
                        left + label + (k - 1) * cell
                    };
                    let edge = if k == 0 { left + label } else { x + cell };
                    let parts = wrap(c, text, edge - x - u(6), fs, true);
                    count = count.max(parts.len() as i32);
                    lines.push((x, edge, parts));
                }
                if j % 2 == 0 {
                    c.fill(
                        rect(left - u(8), y, right + u(6), y + lh * count + u(6)),
                        PAPER,
                    );
                }
                for (x, edge, parts) in lines {
                    for (i, part) in parts.iter().enumerate() {
                        let yy = y + i as i32 * lh;
                        let (color, align) = if x == left {
                            (INK, DT_LEFT)
                        } else {
                            (TEAL, DT_RIGHT)
                        };
                        c.text(
                            rect(x, yy, edge, yy + lh + u(6)),
                            part,
                            fs,
                            true,
                            color,
                            align,
                        );
                    }
                }
                y += lh * count + u(6);
            } else {
                y = paragraph(c, left, right, y, line, body, false, INK) + u(10);
            }
        }
        y - start + u(26)
    }
}
pub fn wrap(c: &mut Canvas, line: &str, width: i32, fs: i32, bold: bool) -> Vec<String> {
    let mut lines = Vec::new();
    let mut text = String::new();
    for word in line.split_whitespace() {
        let old = text.len();
        if old > 0 {
            text.push(' ');
        }
        text.push_str(word);
        if c.measure(&text, fs, bold) > width {
            if old > 0 {
                text.truncate(old);
                lines.push(std::mem::take(&mut text));
                text.push_str(word);
            }
            if c.measure(&text, fs, bold) > width {
                text.clear();
                for ch in word.chars() {
                    let len = text.len();
                    text.push(ch);
                    if len > 0 && c.measure(&text, fs, bold) > width {
                        text.truncate(len);
                        lines.push(std::mem::take(&mut text));
                        text.push(ch);
                    }
                }
            }
        }
    }
    lines.push(text);
    lines
}

pub fn paragraph(
    c: &mut Canvas,
    x: i32,
    r: i32,
    y: i32,
    line: &str,
    fs: i32,
    bold: bool,
    color: Color,
) -> i32 {
    let mut pos = y;
    let h = c.u(fs + 10);
    for text in wrap(c, line, r - x, fs, bold) {
        c.text(rect(x, pos, r, pos + h), &text, fs, bold, color, DT_LEFT);
        pos += h;
    }
    pos
}
