use super::*;

pub type Color = u32;
pub const NAVY: Color = 0x122a40;
pub const INK: Color = 0x162e43;
pub const MUTED: Color = 0x506476;
pub const PAPER: Color = 0xf4f6f7;
pub const WHITE: Color = 0xffffff;
pub const TEAL: Color = 0x006c64;
pub const MINT: Color = 0xd8f1ea;
pub const LINE: Color = 0xd2dde2;
pub const GOLD: Color = 0xffcd74;

fn rgb(v: Color) -> u32 {
    (v & 0xff00) | ((v & 255) << 16) | (v >> 16)
}

pub struct Canvas {
    pub dc: HDC,
    pub w: i32,
    pub h: i32,
    pub dpi: i32,
    old: HGDIOBJ,
    bitmap: HBITMAP,
    font: HGDIOBJ,
    fonts: std::collections::HashMap<(i32, bool), HFONT>,
    pub hits: Vec<(Rect, Action)>,
}

impl Canvas {
    pub unsafe fn new(hwnd: HWND, dpi: i32) -> Self {
        let r = client(hwnd);
        let w = r.w().max(1);
        let h = r.h().max(1);
        let dc = CreateCompatibleDC(null_mut());
        let mut info: BITMAPINFO = zeroed();
        info.bmiHeader.biSize = size_of::<BITMAPINFOHEADER>() as u32;
        info.bmiHeader.biWidth = w;
        info.bmiHeader.biHeight = -h;
        info.bmiHeader.biPlanes = 1;
        info.bmiHeader.biBitCount = 32;
        let mut bits = null_mut();
        let bitmap = CreateDIBSection(dc, &info, DIB_RGB_COLORS, &mut bits, null_mut(), 0);
        let old = SelectObject(dc, bitmap);
        SetBkMode(dc, TRANSPARENT as i32);
        let font = GetCurrentObject(dc, OBJ_FONT as u32);
        Self {
            dc,
            w,
            h,
            dpi,
            bitmap,
            old,
            font,
            fonts: Default::default(),
            hits: Vec::new(),
        }
    }
    pub fn u(&self, v: i32) -> i32 {
        (v * self.dpi + 48) / 96
    }
    pub fn fill(&self, r: Rect, color: Color) {
        if r.w() <= 0 || r.h() <= 0 {
            return;
        }
        unsafe {
            let b = CreateSolidBrush(rgb(color));
            FillRect(self.dc, &r.raw(), b);
            DeleteObject(b);
        }
    }
    fn face(&mut self, size: i32, bold: bool) {
        let height = self.u(size);
        unsafe {
            let f = *self.fonts.entry((size, bold)).or_insert_with(|| {
                CreateFontW(
                    -height,
                    0,
                    0,
                    0,
                    if bold { 650 } else { 400 },
                    0,
                    0,
                    0,
                    DEFAULT_CHARSET as u32,
                    0,
                    0,
                    CLEARTYPE_QUALITY as u32,
                    0,
                    wide("Segoe UI").as_ptr(),
                )
            });
            SelectObject(self.dc, f);
        }
    }
    pub fn measure(&mut self, t: &str, size: i32, bold: bool) -> i32 {
        self.face(size, bold);
        let v = wide(t);
        let mut sz = SIZE { cx: 0, cy: 0 };
        unsafe {
            GetTextExtentPoint32W(self.dc, v.as_ptr(), v.len() as i32 - 1, &mut sz);
        }
        sz.cx
    }
    pub fn text(&mut self, r: Rect, t: &str, size: i32, bold: bool, col: Color, align: u32) {
        if r.w() < 1 || r.b < 0 || r.t >= self.h {
            return;
        }
        self.face(size, bold);
        let mut v = wide(t);
        unsafe {
            SetTextColor(self.dc, rgb(col));
            DrawTextW(
                self.dc,
                v.as_mut_ptr(),
                -1,
                &mut r.raw(),
                DT_SINGLELINE | DT_VCENTER | DT_NOPREFIX | DT_END_ELLIPSIS | align,
            );
        }
    }
    pub fn button(
        &mut self,
        r: Rect,
        label: &str,
        action: Action,
        fg: Color,
        bg: Color,
        size: i32,
    ) {
        self.fill(r, bg);
        self.text(r, label, size, true, fg, DT_CENTER);
        self.hits.push((r, action));
    }
}
impl Drop for Canvas {
    fn drop(&mut self) {
        unsafe {
            SelectObject(self.dc, self.old);
            SelectObject(self.dc, self.font);
            for f in self.fonts.values() {
                DeleteObject(*f);
            }
            DeleteObject(self.bitmap);
            DeleteDC(self.dc);
        }
    }
}
