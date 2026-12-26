// Fonts GDI reads besides TrueType outlines, and how it draws them (DJOS D161): Raph Levien's own Inconsolata, an
// OpenType font of PostScript (CFF) outlines; Inconsolata 2.012's hinted TrueType outlines at the four qualities
// (antialiased, ClearType, not antialiased); kerning pairs (a renamed Inconsolata with a kern table); and a bitmap
// font (.fon: an NE module of FONT resources, here the DJOS console font), at its size and scaled; and (D163) two
// variable fonts, Inconsolata's TrueType one and Source Code's CFF2 one, each named instance a face.  The test makes
// the font files (clc/clc-programs-win32-fonts.lisp font-test-files) and puts them beside the program, which adds them
// for itself, draws, reads its pixels back with GetPixel and prints what it finds, so its lines are the same on
// Windows (which printed the expected ones) and on DJOS.  CLC-QEMU test win32-fonts.  build.bat makes fonts.exe.
#include <windows.h>
#include <stdio.h>

static bool reported;
static wchar_t directory[MAX_PATH];

static void say(const char *format, ...) {
    char line[2048];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

static const wchar_t *beside(const wchar_t *file) {
    static wchar_t path[MAX_PATH];
    swprintf_s(path, MAX_PATH, L"%s%s", directory, file);
    return path;
}

static HFONT font(const wchar_t *face, int height, int quality, int weight = FW_NORMAL) {
    return CreateFontW(height, 0, 0, 0, weight, 0, 0, 0, DEFAULT_CHARSET, OUT_DEFAULT_PRECIS, 0, quality,
                       FIXED_PITCH, face);
}

static int level(COLORREF c) { return (GetRValue(c) + GetGValue(c) + GetBValue(c)) / 3; }

struct Census {
    int ink = 0;        // pixels not white
    int black = 0;      // pure black
    int partial = 0;    // neither black nor white
    int colored = 0;    // red and blue differ
};

static Census census(HDC dc, int x, int y, int width, int height) {
    Census c;
    for (int j = 0; j < height; j++)
        for (int i = 0; i < width; i++) {
            COLORREF p = GetPixel(dc, x + i, y + j);
            if (p != RGB(255, 255, 255)) c.ink++;
            if (p == RGB(0, 0, 0)) c.black++;
            else if (p != RGB(255, 255, 255)) c.partial++;
            if (GetRValue(p) != GetBValue(p)) c.colored++;
        }
    return c;
}

// Rows of the column X from Y down HEIGHT pixels that are partly covered; and columns of the row Y from X across
// WIDTH.
static int partial_rows(HDC dc, int x, int y, int height) {
    int n = 0;
    for (int j = 0; j < height; j++) { int v = level(GetPixel(dc, x, y + j)); if (v > 48 && v < 207) n++; }
    return n;
}

static int partial_columns(HDC dc, int x, int y, int width) {
    int n = 0;
    for (int i = 0; i < width; i++) { int v = level(GetPixel(dc, x + i, y)); if (v > 48 && v < 207) n++; }
    return n;
}

// The ink of the WIDTH by HEIGHT box at X, Y as rows of # and . within its bounding box, joined by /.
static void bitmap(HDC dc, int x, int y, int width, int height, char *out) {
    int x1 = width, y1 = height, x2 = -1, y2 = -1;
    for (int j = 0; j < height; j++)
        for (int i = 0; i < width; i++)
            if (GetPixel(dc, x + i, y + j) != RGB(255, 255, 255)) {
                if (i < x1) x1 = i; if (i > x2) x2 = i; if (j < y1) y1 = j; if (j > y2) y2 = j;
            }
    int n = 0;
    for (int j = y1; j <= y2; j++) {
        for (int i = x1; i <= x2; i++) out[n++] = GetPixel(dc, x + i, y + j) == RGB(0, 0, 0) ? '#' : '.';
        out[n++] = '/';
    }
    out[n ? n - 1 : 0] = 0;
}

static void name_of(HDC dc, char *name, int size) {
    wchar_t face[64] = {};
    GetTextFaceW(dc, 64, face);
    WideCharToMultiByte(CP_UTF8, 0, face, -1, name, size, nullptr, nullptr);
}

static void paint(HWND window) {
    PAINTSTRUCT ps;
    HDC dc = BeginPaint(window, &ps);
    RECT all;
    GetClientRect(window, &all);
    FillRect(dc, &all, (HBRUSH)GetStockObject(WHITE_BRUSH));
    SetBkMode(dc, TRANSPARENT);
    SetTextColor(dc, RGB(0, 0, 0));
    if (reported) { EndPaint(window, &ps); return; }
    reported = true;
    char name[64];
    TEXTMETRICW tm;
    SIZE extent;

    // Levien's Inconsolata: PostScript outlines
    int added = AddFontResourceExW(beside(L"Inconsolata.otf"), FR_PRIVATE, nullptr);
    HFONT cff = font(L"Inconsolata", -40, ANTIALIASED_QUALITY);
    HGDIOBJ old = SelectObject(dc, cff);
    TextOutW(dc, 10, 10, L"Hgo", 3);
    name_of(dc, name, sizeof name);
    GetTextExtentPoint32W(dc, L"Hello", 5, &extent);
    GetTextMetricsW(dc, &tm);
    say("CFF %d %s %d %d %d %d\n", added, name, (int)extent.cx, (int)tm.tmHeight, (int)tm.tmAscent, (int)tm.tmAveCharWidth);
    // the o (the third cell, 20 pixels each): ink around a hole
    Census h = census(dc, 10, 10, 20, 50), o = census(dc, 50, 10, 20, 50);
    COLORREF hole = GetPixel(dc, 60, 10 + tm.tmAscent - 10);
    say("CFF-INK %d %d %d\n", (int)(h.ink > 100), (int)(o.ink > 100), (int)(hole == RGB(255, 255, 255)));
    SelectObject(dc, old);
    DeleteObject(cff);
    say("REMOVED %d\n", RemoveFontResourceExW(beside(L"Inconsolata.otf"), FR_PRIVATE, nullptr));

    // Inconsolata 2.012: hinted outlines at each quality
    added = AddFontResourceExW(beside(L"Inconsolata-Regular.ttf"), FR_PRIVATE, nullptr);
    HFONT gray = font(L"Inconsolata", -15, ANTIALIASED_QUALITY);
    HFONT clear = font(L"Inconsolata", -15, CLEARTYPE_QUALITY);
    HFONT mono = font(L"Inconsolata", -15, NONANTIALIASED_QUALITY);
    old = SelectObject(dc, gray);
    GetTextMetricsW(dc, &tm);
    TextOutW(dc, 10, 80, L"H", 1);
    TextOutW(dc, 30, 80, L"Hello", 5);
    GetTextExtentPoint32W(dc, L"H", 1, &extent);
    // the H: its crossbar snapped to whole rows (none partly covered down its middle column), its stems not to whole
    // columns (GDI hints grayscale text up and down only)
    int rows = partial_rows(dc, 10 + extent.cx / 2, 80, tm.tmHeight);
    int columns = partial_columns(dc, 10, 80 + tm.tmAscent - (tm.tmAscent - tm.tmInternalLeading) * 3 / 4, extent.cx);
    Census g = census(dc, 30, 80, 60, 20);
    SelectObject(dc, clear);
    TextOutW(dc, 110, 80, L"Hello", 5);
    Census c = census(dc, 110, 80, 60, 20);
    SelectObject(dc, mono);
    TextOutW(dc, 190, 80, L"Hello", 5);
    Census m = census(dc, 190, 80, 60, 20);
    say("TT %d %d %d %d\n", added, (int)tm.tmHeight, (int)tm.tmAscent, (int)extent.cx);
    say("HINT %d %d\n", rows, (int)(columns > 0));
    say("GRAY %d %d\n", (int)(g.partial > 0), g.colored);
    say("CLEARTYPE %d\n", (int)(c.colored > 0));
    say("MONO %d %d\n", (int)(m.black > 20), m.partial);
    // the font's own hinting, not antialiased: the H and the n at two sizes, pixel for pixel
    static const int sizes[] = {15, 24};
    static const wchar_t *letters[] = {L"H", L"n"};
    for (int size : sizes) {
        HFONT f = font(L"Inconsolata", -size, NONANTIALIASED_QUALITY);
        HGDIOBJ before = SelectObject(dc, f);
        for (const wchar_t *letter : letters) {
            RECT box = {300, 80, 340, 120};
            FillRect(dc, &box, (HBRUSH)GetStockObject(WHITE_BRUSH));
            TextOutW(dc, 300, 80, letter, 1);
            char rows[2048];
            bitmap(dc, 300, 80, 40, 40, rows);
            say("MONO-%c%d %s\n", (char)letter[0], size, rows);
        }
        SelectObject(dc, before);
        DeleteObject(f);
    }
    SelectObject(dc, old);
    DeleteObject(gray);
    DeleteObject(clear);
    DeleteObject(mono);

    // kerning pairs, scaled to the font's size
    added = AddFontResourceExW(beside(L"inconsolata-kern.ttf"), FR_PRIVATE, nullptr);
    HFONT kerned = font(L"Inconsolata Kern", -50, ANTIALIASED_QUALITY);
    old = SelectObject(dc, kerned);
    name_of(dc, name, sizeof name);
    DWORD count = GetKerningPairsW(dc, 0, nullptr);
    KERNINGPAIR pairs[16] = {};
    DWORD got = GetKerningPairsW(dc, 16, pairs);
    say("KERN %d %s %d %d", added, name, (int)count, (int)got);
    for (DWORD k = 0; k < got && k < 16; k++) say(" %c%c%d", pairs[k].wFirst, pairs[k].wSecond, pairs[k].iKernAmount);
    say("\n");
    SelectObject(dc, old);
    DeleteObject(kerned);

    // a bitmap font, at its size and twice it
    added = AddFontResourceExW(beside(L"djos-console.fon"), FR_PRIVATE, nullptr);
    HFONT bitmap = font(L"DJOS Console", 16, DEFAULT_QUALITY);
    old = SelectObject(dc, bitmap);
    name_of(dc, name, sizeof name);
    GetTextMetricsW(dc, &tm);
    GetTextExtentPoint32W(dc, L"Hello", 5, &extent);
    TextOutW(dc, 10, 120, L"H", 1);
    Census b = census(dc, 10, 120, 8, 16);
    say("FON %d %s %d %d %d %d %d %d %d\n", added, name, (int)tm.tmHeight, (int)tm.tmAscent, (int)tm.tmAveCharWidth,
        (int)(tm.tmPitchAndFamily & 15), (int)extent.cx, b.black, b.partial);
    HFONT bigger = font(L"DJOS Console", 32, DEFAULT_QUALITY);
    SelectObject(dc, bigger);
    GetTextMetricsW(dc, &tm);
    GetTextExtentPoint32W(dc, L"Hello", 5, &extent);
    TextOutW(dc, 40, 120, L"H", 1);
    Census b2 = census(dc, 40, 120, 16, 32);
    say("FON32 %d %d %d %d\n", (int)tm.tmHeight, (int)extent.cx, b2.black, b2.partial);
    SelectObject(dc, old);
    DeleteObject(bitmap);
    DeleteObject(bigger);

    // variable fonts: the named instances of Inconsolata's TrueType one and Source Code's CFF2 one, each a face of
    // its own; the face name, tmWeight, an extent and the stem of an l not antialiased, at each of eight
    int vt = AddFontResourceExW(beside(L"Inconsolata-wdth-wght.ttf"), FR_PRIVATE, nullptr);
    int vc = AddFontResourceExW(beside(L"SourceCodeVF-Upright.otf"), FR_PRIVATE, nullptr);
    say("VAR-ADD %d %d\n", vt, vc);
    struct Instance { const wchar_t *face; int weight; };
    static const Instance instances[] = {
        {L"Inconsolata", 400}, {L"Inconsolata", 700}, {L"Inconsolata Condensed", 700}, {L"Inconsolata ExtraLight", 200},
        {L"Inconsolata UltraExpanded Black", 900}, {L"SourceCodeVF", 400}, {L"SourceCodeVF Black", 900},
        {L"SourceCodeVF ExtraLight", 200}};
    for (const Instance &i : instances) {
        HFONT f = font(i.face, -40, NONANTIALIASED_QUALITY, i.weight);
        HGDIOBJ before = SelectObject(dc, f);
        name_of(dc, name, 64);
        GetTextMetricsW(dc, &tm);
        GetTextExtentPoint32W(dc, L"MMMM", 4, &extent);
        RECT box = {300, 80, 400, 140};
        FillRect(dc, &box, (HBRUSH)GetStockObject(WHITE_BRUSH));
        TextOutW(dc, 300, 80, L"l", 1);
        int stem = 0;
        for (int x = 300; x < 400; x++) if (GetPixel(dc, x, 80 + tm.tmAscent - 12) == RGB(0, 0, 0)) stem++;
        say("VAR %s %d %d %d\n", name, (int)tm.tmWeight, (int)extent.cx, stem);
        SelectObject(dc, before);
        DeleteObject(f);
    }
    // the font's own hinting at instances, pixel for pixel; the ExtraLight's thin strokes need dropout control
    // (D164: its n's stems)
    struct Sample { const wchar_t *face; int weight; int size; const wchar_t *letter; };
    auto glyph_rows = [&](const char *tag, const Sample &i) {
        HFONT f = font(i.face, -i.size, NONANTIALIASED_QUALITY, i.weight);
        HGDIOBJ before = SelectObject(dc, f);
        RECT box = {300, 80, 340, 120};
        FillRect(dc, &box, (HBRUSH)GetStockObject(WHITE_BRUSH));
        TextOutW(dc, 300, 80, i.letter, 1);
        char rows[2048];
        ::bitmap(dc, 300, 80, 40, 40, rows);
        say("%s %d %c%d %s\n", tag, i.weight, (char)i.letter[0], i.size, rows);
        SelectObject(dc, before);
        DeleteObject(f);
    };
    static const Sample samples[] = {
        {L"Inconsolata Condensed", 700, 15, L"n"}, {L"Inconsolata ExtraLight", 200, 20, L"n"},
        {L"Inconsolata ExtraLight", 200, 20, L"o"}, {L"Inconsolata UltraExpanded Black", 900, 15, L"a"}};
    for (const Sample &i : samples) glyph_rows("VAR-MONO", i);

    // D164: Windows 11's own variable fonts, when they are beside the program: instances named by the STAT table
    // (Segoe UI Variable's optical size first), the 31 characters of a LOGFONT's name, cvar's control values (the
    // first two need them) and the Bold of a named family
    int vs = AddFontResourceExW(beside(L"SegUIVar.ttf"), FR_PRIVATE, nullptr);
    int vb = AddFontResourceExW(beside(L"bahnschrift.ttf"), FR_PRIVATE, nullptr);
    if (vs && vb) {
        static const Sample windows[] = {
            {L"Segoe UI Variable Small Light", 300, 20, L"n"}, {L"Segoe UI Variable Small", 700, 24, L"o"},
            {L"Segoe UI Variable Text", 700, 15, L"e"}, {L"Bahnschrift SemiBold SemiConden", 600, 16, L"R"}};
        for (const Sample &i : windows) glyph_rows("WIN-MONO", i);
    } else {
        say("WIN-FONTS-ABSENT\n");
    }
    EndPaint(window, &ps);
    PostMessageW(window, WM_CLOSE, 0, 0);
}

static LRESULT CALLBACK window_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_PAINT: paint(window); return 0;
    case WM_DESTROY: PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE, PWSTR, int) {
    DWORD n = GetModuleFileNameW(nullptr, directory, MAX_PATH);
    while (n > 0 && directory[n - 1] != L'\\') n--;
    directory[n] = 0;
    WNDCLASSW wc = {};
    wc.lpfnWndProc = window_proc;
    wc.hInstance = instance;
    wc.hCursor = LoadCursorW(nullptr, (LPCWSTR)IDC_ARROW);
    wc.lpszClassName = L"DjosFonts";
    RegisterClassW(&wc);
    RECT r = {0, 0, 440, 200};
    AdjustWindowRect(&r, WS_OVERLAPPEDWINDOW, FALSE);
    HWND window = CreateWindowW(L"DjosFonts", L"Fonts", WS_OVERLAPPEDWINDOW | WS_VISIBLE, 40, 40, r.right - r.left,
                                r.bottom - r.top, nullptr, nullptr, instance, nullptr);
    SetForegroundWindow(window);
    MSG message;
    while (GetMessageW(&message, nullptr, 0, 0) > 0) {
        TranslateMessage(&message);
        DispatchMessageW(&message);
    }
    say("FONTS-EXIT\n");
    return 0;
}
