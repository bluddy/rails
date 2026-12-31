#![windows_subsystem = "windows"]
use serde_json::{json, Value};
use std::{
    cell::RefCell,
    fs,
    io::{self, BufRead},
    mem::{size_of, zeroed},
    path::{Path, PathBuf},
    ptr::{null, null_mut},
    sync::{Arc, Mutex},
};
use windows_sys::Win32::{
    Foundation::*,
    Graphics::Gdi::*,
    System::{LibraryLoader::GetModuleHandleW, Threading::*},
    UI::{HiDpi::*, Input::KeyboardAndMouse::*, WindowsAndMessaging::*},
};
mod draw;
mod page;
mod reports;
use draw::*;
use page::*;

fn wide(t: &str) -> Vec<u16> {
    t.encode_utf16().chain(Some(0)).collect()
}
#[derive(Clone, Copy, Default, PartialEq)]
struct Rect {
    l: i32,
    t: i32,
    r: i32,
    b: i32,
}
fn rect(l: i32, t: i32, r: i32, b: i32) -> Rect {
    Rect { l, t, r, b }
}
impl Rect {
    fn w(self) -> i32 {
        self.r - self.l
    }
    fn h(self) -> i32 {
        self.b - self.t
    }
    fn raw(self) -> RECT {
        RECT {
            left: self.l,
            top: self.t,
            right: self.r,
            bottom: self.b,
        }
    }
    fn contains(self, x: i32, y: i32) -> bool {
        x >= self.l && x < self.r && y >= self.t && y < self.b
    }
    fn coords(self) -> [i32; 4] {
        [self.l, self.t, self.r, self.b]
    }
}
impl From<RECT> for Rect {
    fn from(r: RECT) -> Self {
        rect(r.left, r.top, r.right, r.bottom)
    }
}
unsafe fn client(w: HWND) -> Rect {
    let mut r = zeroed();
    GetClientRect(w, &mut r);
    r.into()
}
unsafe fn frame(w: HWND) -> Rect {
    let mut r = zeroed();
    GetWindowRect(w, &mut r);
    r.into()
}
unsafe fn area(w: HWND) -> Rect {
    let mut m: MONITORINFO = zeroed();
    m.cbSize = size_of::<MONITORINFO>() as u32;
    GetMonitorInfoW(MonitorFromWindow(w, MONITOR_DEFAULTTONEAREST), &mut m);
    m.rcWork.into()
}
unsafe extern "system" fn find(w: HWND, arg: LPARAM) -> i32 {
    let (pid, game) = &mut *(arg as *mut (u32, HWND));
    let mut id = 0;
    GetWindowThreadProcessId(w, &mut id);
    if id == *pid {
        let mut title = [0u16; 128];
        let n = GetWindowTextW(w, title.as_mut_ptr(), 128) as usize;
        if !String::from_utf16_lossy(&title[..n]).starts_with("Open Railroad Tycoon") {
            return 1;
        }
        *game = w;
        if IsWindowVisible(w) != 0 {
            return 0;
        }
    }
    1
}
type Inbox = Arc<Mutex<Option<Value>>>;
struct App {
    hwnd: HWND,
    game: HWND,
    parent: HANDLE,
    dpi: i32,
    config: PathBuf,
    sizing: bool,
    dock: bool,
    closed: bool,
    hidden: bool,
    save_due: bool,
    page: Page,
    data: Value,
    inbox: Inbox,
    canvas: Option<Canvas>,
}
thread_local! { static APP:RefCell<Option<App>>=const {RefCell::new(None)}; }
impl App {
    unsafe fn save(&mut self) {
        if IsIconic(self.hwnd) != 0 {
            return;
        }
        let p = &self.page;
        let settings = json!({"bounds":frame(self.hwnd).coords(),"dock":self.dock,"size":p.size,
            "follow":p.follow,"topic":p.topic,"scroll":p.scroll[6],"tab":p.tab});
        let _ = fs::write(&self.config, settings.to_string());
        self.save_due = false;
    }
    unsafe fn place(&mut self, initial: bool) {
        if IsIconic(self.hwnd) != 0 || IsIconic(self.game) != 0 {
            return;
        }
        let b = frame(self.game);
        let a = area(self.game);
        let r = frame(self.hwnd);
        if !self.dock && (!initial || b.r <= r.l || b.l >= r.r || b.b <= r.t || b.t >= r.b) {
            return;
        }
        if a.w() - b.w() < 720 * self.dpi / 96 {
            self.dock = false;
            return;
        }
        let mut x = b.r;
        let mut w = r.w();
        let y = b.t.clamp(a.t, (a.b - r.h()).max(a.t));
        let flags = SWP_NOZORDER | SWP_NOACTIVATE;
        if initial && a.r - b.r < w && a.w() - b.w() >= 720 * self.dpi / 96 {
            w = w.min(a.w() - b.w());
            x = a.r - w;
            SetWindowPos(
                self.game,
                null_mut(),
                x - b.w(),
                b.t,
                0,
                0,
                flags | SWP_NOSIZE,
            );
        } else if a.r - b.r < w && b.l - a.l > a.r - b.r {
            x = b.l - w
        }
        if r.l != x || r.t != y || r.w() != w {
            SetWindowPos(self.hwnd, null_mut(), x, y, w, r.h(), flags);
        }
    }
    unsafe fn invalidate(&self) {
        InvalidateRect(self.hwnd, null(), 0);
    }
    unsafe fn tick(&mut self) {
        if WaitForSingleObject(self.parent, 0) != WAIT_TIMEOUT {
            self.save();
            PostQuitMessage(0);
            return;
        }
        let next = self.inbox.lock().unwrap().take();
        if let Some(next) = next {
            let raise =
                next["raise"] != self.data["raise"] && next["raise"].as_u64().unwrap_or(0) > 0;
            self.data = next;
            if raise {
                self.closed = false;
                self.hidden = false;
                ShowWindow(self.hwnd, SW_RESTORE);
                self.place(true);
                SetForegroundWindow(self.hwnd);
            }
            self.page.update(&self.data);
            self.invalidate();
        }
        if self.dock && !self.closed && !self.sizing {
            let hide = IsIconic(self.game) != 0;
            if hide != self.hidden {
                ShowWindow(self.hwnd, if hide { SW_HIDE } else { SW_SHOWNOACTIVATE });
                self.hidden = hide;
            }
            if !hide {
                self.place(false);
            }
        }
        if self.save_due {
            self.save();
        }
    }
    unsafe fn paint(&mut self, dc: HDC) {
        let r = client(self.hwnd);
        if r.w() < 1 || r.h() < 1 {
            return;
        }
        if self
            .canvas
            .as_ref()
            .is_none_or(|c| c.w != r.w() || c.h != r.h())
        {
            self.canvas = Some(Canvas::new(self.hwnd, self.dpi));
        }
        let c = self.canvas.as_mut().unwrap();
        c.hits.clear();
        self.page.draw(c, &self.data, self.dock);
        if !dc.is_null() {
            BitBlt(dc, 0, 0, c.w, c.h, c.dc, 0, 0, SRCCOPY);
        }
    }
    unsafe fn input(&mut self, m: u32, w: WPARAM, l: LPARAM) -> Option<isize> {
        let x = l as i16 as i32;
        let y = (l >> 16) as i16 as i32;
        match m {
            WM_TIMER => {
                self.tick();
                return Some(0);
            }
            WM_PRINTCLIENT => {
                self.paint(w as HDC);
                return Some(0);
            }
            WM_PAINT => {
                let mut ps = zeroed();
                let dc = BeginPaint(self.hwnd, &mut ps);
                self.paint(dc);
                EndPaint(self.hwnd, &ps);
                return Some(0);
            }
            WM_CLOSE => {
                self.closed = true;
                self.save();
                ShowWindow(self.hwnd, SW_HIDE);
                return Some(0);
            }
            WM_GETMINMAXINFO => {
                let info = &mut *(l as *mut MINMAXINFO);
                info.ptMinTrackSize = POINT {
                    x: 720 * self.dpi / 96,
                    y: 480 * self.dpi / 96,
                };
                return Some(0);
            }
            WM_ENTERSIZEMOVE => {
                self.sizing = true;
            }
            WM_MOVING => {
                self.dock = false;
            }
            WM_SIZING if self.dock => {
                // Dragging the shared edge moves Rails without resizing its canvas.
                let r = &mut *(l as *mut RECT);
                let game = frame(self.game);
                let work = area(self.game);
                let right = frame(self.hwnd).l >= game.r;
                if right {
                    r.left = r.left.max(work.l + game.w());
                    r.right = r.right.min(work.r);
                } else {
                    r.right = r.right.min(work.r - game.w());
                    r.left = r.left.max(work.l);
                }
                let x = if right { r.left - game.w() } else { r.right };
                if x != game.l {
                    SetWindowPos(
                        self.game,
                        null_mut(),
                        x,
                        game.t,
                        0,
                        0,
                        SWP_NOZORDER | SWP_NOACTIVATE | SWP_NOSIZE,
                    );
                }
                return Some(1);
            }
            WM_EXITSIZEMOVE => {
                self.sizing = false;
                self.place(false);
                self.save();
            }
            WM_SIZE => {
                self.invalidate();
                return None;
            }
            WM_MOUSEWHEEL => self.page.wheel(-((w >> 16) as i16 as i32), self.dpi),
            WM_LBUTTONDOWN => {
                let action = self
                    .canvas
                    .as_ref()
                    .and_then(|c| c.hits.iter().rev().find(|h| h.0.contains(x, y)))
                    .map(|h| h.1);
                if let Some(Action::Dock) = action {
                    self.dock = !self.dock;
                    if self.dock {
                        self.place(true);
                    }
                } else {
                    self.page.action(action, &self.data, x, y);
                }
            }
            WM_CHAR => self.page.key(w as u32),
            WM_KEYDOWN if w == VK_F11 as usize => {
                SetForegroundWindow(self.game);
                return Some(0);
            }
            _ => return None,
        }
        self.save_due = true;
        self.invalidate();
        Some(0)
    }
}
unsafe extern "system" fn handler(h: HWND, m: u32, w: usize, l: isize) -> isize {
    if m == WM_ERASEBKGND {
        return 1;
    }
    let r = APP.with(|s| {
        s.try_borrow_mut()
            .ok()
            .and_then(|mut a| a.as_mut().and_then(|app| app.input(m, w, l)))
    });
    r.unwrap_or_else(|| DefWindowProcW(h, m, w, l))
}
fn main() {
    unsafe { run() }
}
// The OCaml runtime can return a process handle on Windows. Resolve the
// native PID of the launcher in the same snapshot as our own process.
unsafe fn launcher() -> Option<u32> {
    use windows_sys::Win32::System::Diagnostics::ToolHelp::*;
    let snapshot = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    if snapshot == INVALID_HANDLE_VALUE {
        return None;
    }
    let mut entry: PROCESSENTRY32W = zeroed();
    entry.dwSize = size_of::<PROCESSENTRY32W>() as u32;
    let mut ok = Process32FirstW(snapshot, &mut entry);
    let mut parent = None;
    while ok != 0 {
        if entry.th32ProcessID == GetCurrentProcessId() {
            parent = Some(entry.th32ParentProcessID);
            break;
        }
        ok = Process32NextW(snapshot, &mut entry);
    }
    CloseHandle(snapshot);
    parent
}
unsafe fn run() {
    if std::env::args().nth(1).as_deref() != Some("--rails") {
        return;
    }
    let Some(pid) = launcher() else { return };
    SetProcessDPIAware();
    let parent = OpenProcess(0x100000, 0, pid);
    if parent.is_null() {
        return;
    }
    let mut found = (pid, null_mut::<std::ffi::c_void>());
    for _ in 0..200 {
        EnumWindows(Some(find), &mut found as *mut _ as isize);
        if !found.1.is_null() {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(40));
    }
    let game = found.1;
    if game.is_null() {
        return;
    }
    let home = std::env::current_exe()
        .unwrap()
        .parent()
        .unwrap()
        .to_path_buf();
    let config = home.join("plus-settings.json");
    let opts: Value = fs::read(&config)
        .ok()
        .and_then(|s| serde_json::from_slice(&s).ok())
        .unwrap_or(Value::Null);
    let dpi = GetDpiForSystem() as i32;
    let area = area(game);
    // On a narrow display leave the window movable instead of putting
    // the controls beyond the edge of the desktop.
    let dock =
        opts["dock"].as_bool().unwrap_or(true) && area.w() - frame(game).w() >= 720 * dpi / 96;
    let bounds = &opts["bounds"];
    let x = bounds[0].as_i64().unwrap_or(area.l as i64) as i32;
    let y = bounds[1].as_i64().unwrap_or(area.t as i64) as i32;
    let w = (bounds[2].as_i64().unwrap_or((x + 1060 * dpi / 96) as i64) as i32 - x)
        .max(720 * dpi / 96)
        .min(area.w());
    let h = (bounds[3].as_i64().unwrap_or((y + 980 * dpi / 96) as i64) as i32 - y)
        .max(480 * dpi / 96)
        .min(area.h());
    let class = wide("RailsPlusPage");
    let instance = GetModuleHandleW(null());
    let mut cls: WNDCLASSW = zeroed();
    cls.lpfnWndProc = Some(handler);
    cls.hInstance = instance;
    cls.lpszClassName = class.as_ptr();
    cls.hCursor = LoadCursorW(null_mut(), IDC_ARROW);
    cls.style = CS_HREDRAW | CS_VREDRAW;
    RegisterClassW(&cls);
    let hwnd = CreateWindowExW(
        0,
        class.as_ptr(),
        wide("Rails  |  Plus Page").as_ptr(),
        WS_OVERLAPPEDWINDOW & !WS_MAXIMIZEBOX,
        x.clamp(area.l, area.r - w),
        y.clamp(area.t, area.b - h),
        w,
        h,
        null_mut(),
        null_mut(),
        instance,
        null(),
    );
    if hwnd.is_null() {
        return;
    }
    let inbox: Inbox = Default::default();
    let tx = inbox.clone();
    std::thread::spawn(move || {
        for line in io::stdin().lock().lines().map_while(Result::ok) {
            if let Ok(v) = serde_json::from_str(&line) {
                *tx.lock().unwrap() = Some(v);
            }
        }
    });
    let page = Page::new(&home, &opts);
    let mut app = App {
        hwnd,
        game,
        parent,
        dpi,
        config,
        dock,
        closed: false,
        hidden: false,
        save_due: false,
        sizing: false,
        page,
        data: Value::Null,
        inbox,
        canvas: None,
    };
    app.place(true);
    APP.with(|s| *s.borrow_mut() = Some(app));
    ShowWindow(hwnd, SW_SHOWNOACTIVATE);
    SetTimer(hwnd, 1, 90, None);
    let mut msg: MSG = zeroed();
    while GetMessageW(&mut msg, null_mut(), 0, 0) > 0 {
        TranslateMessage(&msg);
        DispatchMessageW(&msg);
    }
    CloseHandle(parent);
}
