use super::*;

struct Sheet<'a> {
    c: &'a mut Canvas,
    y: i32,
    size: i32,
    left: i32,
    right: i32,
}

fn field(row: &Value, i: usize) -> &str {
    row[i].as_str().unwrap_or("—")
}

impl Sheet<'_> {
    fn title(&mut self, s: &str) {
        self.y += self.c.u(16);
        let x = self.left + self.c.u(6);
        self.y =
            paragraph(self.c, x, self.right, self.y, s, self.size + 7, true, NAVY) + self.c.u(10);
    }
    fn note(&mut self, s: &str) {
        let x = self.left + self.c.u(6);
        self.y =
            paragraph(self.c, x, self.right, self.y, s, self.size, false, MUTED) + self.c.u(16);
    }
    fn cells(&mut self, values: &[&str], widths: &[i32], heading: bool, odd: bool) {
        let c = &mut self.c;
        let size = if heading {
            self.size.clamp(16, 20)
        } else {
            self.size
        };
        let pad = c.u(11);
        let mut x = self.left;
        let mut cols = Vec::new();
        let mut lines = 1;
        for (i, (&s, &w)) in values.iter().zip(widths).enumerate() {
            let right = if i + 1 == widths.len() {
                self.right
            } else {
                x + (self.right - self.left) * w / 100
            };
            let bold = heading || i == 0;
            let parts = wrap(c, s, (right - x - 2 * pad).max(1), size, bold);
            lines = lines.max(parts.len() as i32);
            cols.push((x + pad, right - pad, parts, bold));
            x = right;
        }
        let height = c.u(size + 8);
        let bottom = self.y + lines * height + c.u(20);
        if bottom > 0 && self.y < c.h {
            c.fill(
                rect(self.left, self.y, self.right, bottom),
                if heading {
                    NAVY
                } else if odd {
                    0xe8efef
                } else {
                    WHITE
                },
            );
            for (i, (l, r, parts, bold)) in cols.into_iter().enumerate() {
                let mut y = self.y + c.u(10);
                for line in parts {
                    c.text(
                        rect(l, y, r, y + height),
                        &line,
                        size,
                        bold,
                        if heading {
                            WHITE
                        } else if i == 0 {
                            TEAL
                        } else {
                            INK
                        },
                        DT_LEFT,
                    );
                    y += height;
                }
            }
            c.fill(rect(self.left, bottom - 1, self.right, bottom), LINE);
        }
        self.y = bottom;
    }
    fn table(&mut self, head: &[&str], widths: &[i32], rows: &Value) {
        self.cells(head, widths, true, false);
        if let Some(rows) = rows.as_array() {
            for (i, row) in rows.iter().enumerate() {
                let cols: Vec<_> = (0..head.len()).map(|j| field(row, j)).collect();
                self.cells(&cols, widths, false, i % 2 == 1);
            }
        }
        self.y += self.c.u(16);
    }
}

pub fn render(c: &mut Canvas, d: &Value, tab: usize, top: i32, scroll: i32, size: i32) -> i32 {
    let start = top - scroll;
    let mut s = Sheet {
        left: c.u(20),
        right: c.w - c.u(28),
        y: start + c.u(8),
        size,
        c,
    };
    if tab != 2 && tab != 3 && d["active"] != true {
        s.title("Start a railroad to see this report.");
        s.note("Engines, Keys and the Manual are available now.");
        return s.y - start;
    }
    match tab {
        0 => {
            let rows = &d["cargo"];
            let count = rows.as_array().map_or(0, Vec::len);
            s.title("Station supply and demand");
            if count == 0 {
                s.note("Build a depot, station or terminal to see its cargo here.")
            } else {
                s.note("Supply counts full cars. <1 means a partial load. Demand lists what each station will pay for.");
                s.table(
                    &["Station", "Rate", "Supply · cars", "Demand"],
                    &[23, 15, 32, 30],
                    rows,
                );
            }
        }
        1 => {
            s.title("Train routes and earnings");
            let year = d["year"].as_i64().unwrap_or(0);
            if let Some(rows) = d["trains"].as_array() {
                if rows.is_empty() {
                    s.note("Choose Build → Train at an engine shop, or press F7.")
                } else {
                    s.note("Each car shows the percentage loaded. A dash means a separate year total is unavailable.");
                    for row in rows {
                        s.cells(
                            &[
                                "Train",
                                &format!("{}", year - 1),
                                &format!("{year} to date"),
                            ],
                            &[48, 26, 26],
                            true,
                            false,
                        );
                        s.cells(
                            &[field(row, 0), field(row, 1), field(row, 2)],
                            &[48, 26, 26],
                            false,
                            false,
                        );
                        s.cells(&["Route", field(row, 3)], &[22, 78], false, true);
                        s.cells(&["Orders", field(row, 4)], &[22, 78], false, false);
                        s.cells(&["Cars", field(row, 5)], &[22, 78], false, true);
                        s.y += s.c.u(20);
                    }
                }
            }
        }
        2 => {
            if let Some(groups) = d["engines"].as_array() {
                for group in groups {
                    s.title(&format!(
                        "Locomotives · {}",
                        group["region"].as_str().unwrap_or("")
                    ));
                    s.table(
                        &["Engine", "Year", "mph", "Power (hp)", "Cost"],
                        &[34, 13, 11, 18, 24],
                        &group["rows"],
                    );
                }
            }
        }
        3 => {
            if let Some(rows) = d["keys"].as_array() {
                let mut odd = false;
                for row in rows {
                    if row[1].is_null() {
                        s.title(field(row, 0));
                        s.cells(&["Key", "Action"], &[29, 71], true, false);
                        odd = false;
                    } else {
                        s.cells(&[field(row, 0), field(row, 1)], &[29, 71], false, odd);
                        odd = !odd;
                    }
                }
            }
        }
        4 => {
            s.title("Railroads and shareholders");
            if let Some(rows) = d["companies"].as_array() {
                for row in rows {
                    s.cells(&[field(row, 0)], &[100], true, false);
                    s.cells(
                        &["Stock price", field(row, 1), "Net worth", field(row, 2)],
                        &[24, 23, 23, 30],
                        false,
                        false,
                    );
                    s.cells(
                        &["Cash", field(row, 3), "Bonds", field(row, 4)],
                        &[24, 23, 23, 30],
                        false,
                        true,
                    );
                    s.cells(
                        &[
                            "Public shares",
                            field(row, 5),
                            "Treasury shares",
                            field(row, 6),
                        ],
                        &[24, 23, 23, 30],
                        false,
                        false,
                    );
                    s.y += s.c.u(18);
                }
                if rows.len() == 1 {
                    s.note("No rival railroad has opened yet.")
                }
            }
        }
        _ => {
            s.title("Retirement estimate");
            s.table(
                &["Career measure", "Current result"],
                &[52, 48],
                &d["goals"],
            );
            s.note("Raise net worth and gain control of rival railroads to increase your bonus. At one million, difficulty and years in business also count.");
            s.note("The game ends at a fiscal close after 100 years. For early retirement, choose Actions → Retire.");
        }
    }
    s.y - start + s.c.u(18)
}
