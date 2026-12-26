// GDI's dashed and geometric pens (caps and joins), arcs, pies and chords, and TrueType text: Raph Levien's
// Inconsolata, regular, bold and italic (DJOS D160).  The program adds the font files beside it for itself
// (AddFontResourceExW, FR_PRIVATE), draws in its window, then reads its own pixels back with GetPixel and prints what
// it finds, so its lines are the same on Windows (which printed the expected ones) and on DJOS.  DJOS's CLC-QEMU
// test win32-drawing (clc/clc-programs-win32-fonts.lisp) runs it.  build.bat makes drawing.exe.
#include <windows.h>
#include <stdio.h>

static bool reported;

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

static bool is(HDC dc, int x, int y, COLORREF color) { return GetPixel(dc, x, y) == color; }

static bool dark(COLORREF c) { return GetRValue(c) + GetGValue(c) + GetBValue(c) < 384; }

// How many pixels of the rectangle are dark, and how many of its columns have any.
static void ink(HDC dc, int x, int y, int width, int height, int *pixels, int *columns) {
    *pixels = *columns = 0;
    for (int i = 0; i < width; i++) {
        bool any = false;
        for (int j = 0; j < height; j++)
            if (dark(GetPixel(dc, x + i, y + j))) { ++*pixels; any = true; }
        if (any) ++*columns;
    }
}

// How far right the ink of the upper half of the rectangle's inked rows lies from that of the lower half, in pixels.
static double slant(HDC dc, int x, int y, int width, int height) {
    int first = -1, last = -1;
    for (int j = 0; j < height; j++)
        for (int i = 0; i < width; i++)
            if (dark(GetPixel(dc, x + i, y + j))) { if (first < 0) first = j; last = j; break; }
    if (first < 0) return 0;
    int middle = (first + last) / 2;
    double sum[2] = {0, 0}, count[2] = {0, 0};
    for (int j = first; j <= last; j++)
        for (int i = 0; i < width; i++)
            if (dark(GetPixel(dc, x + i, y + j))) { int half = j > middle; sum[half] += i; count[half] += 1; }
    if (!count[0] || !count[1]) return 0;
    return sum[0] / count[0] - sum[1] / count[1];
}

static HFONT font(int weight, bool italic) {
    return CreateFontW(-24, 0, 0, 0, weight, italic, 0, 0, DEFAULT_CHARSET, OUT_TT_PRECIS, 0, NONANTIALIASED_QUALITY,
                       FIXED_PITCH, L"Inconsolata");
}

static void paint(HWND window) {
    PAINTSTRUCT ps;
    HDC dc = BeginPaint(window, &ps);
    RECT all;
    GetClientRect(window, &all);
    FillRect(dc, &all, (HBRUSH)GetStockObject(WHITE_BRUSH));
    const COLORREF red = RGB(255, 0, 0), blue = RGB(0, 0, 255), green = RGB(0, 255, 0), white = RGB(255, 255, 255);

    // a dashed cosmetic pen
    HPEN dash = CreatePen(PS_DASH, 1, red);
    HGDIOBJ old_pen = SelectObject(dc, dash);
    MoveToEx(dc, 10, 20, nullptr);
    LineTo(dc, 210, 20);
    // geometric pens 10 wide: flat and round caps; miter and bevel joins
    LOGBRUSH lb = {BS_SOLID, blue, 0};
    HPEN flat = ExtCreatePen(PS_GEOMETRIC | PS_SOLID | PS_ENDCAP_FLAT | PS_JOIN_MITER, 10, &lb, 0, nullptr);
    HPEN round = ExtCreatePen(PS_GEOMETRIC | PS_SOLID | PS_ENDCAP_ROUND | PS_JOIN_ROUND, 10, &lb, 0, nullptr);
    HPEN bevel = ExtCreatePen(PS_GEOMETRIC | PS_SOLID | PS_ENDCAP_FLAT | PS_JOIN_BEVEL, 10, &lb, 0, nullptr);
    SelectObject(dc, flat);
    MoveToEx(dc, 20, 60, nullptr);
    LineTo(dc, 120, 60);
    POINT miter_points[] = {{150, 110}, {200, 60}, {250, 110}};
    Polyline(dc, miter_points, 3);
    SelectObject(dc, round);
    MoveToEx(dc, 20, 90, nullptr);
    LineTo(dc, 120, 90);
    SelectObject(dc, bevel);
    POINT bevel_points[] = {{280, 110}, {330, 60}, {380, 110}};
    Polyline(dc, bevel_points, 3);
    // a pie (the upper right quarter), an arc (the upper half) and a chord
    HBRUSH green_brush = CreateSolidBrush(green);
    HGDIOBJ old_brush = SelectObject(dc, green_brush);
    SelectObject(dc, GetStockObject(NULL_PEN));
    Pie(dc, 20, 140, 121, 241, 120, 190, 70, 140);
    HPEN red_pen = CreatePen(PS_SOLID, 1, red);
    SelectObject(dc, red_pen);
    Arc(dc, 140, 140, 241, 241, 240, 190, 140, 190);
    SelectObject(dc, GetStockObject(NULL_PEN));
    Chord(dc, 260, 140, 361, 241, 360, 190, 260, 190);
    SelectObject(dc, old_pen);
    SelectObject(dc, old_brush);
    // Inconsolata: regular, bold, italic
    HFONT regular = font(FW_NORMAL, false), bold = font(FW_BOLD, false), italic = font(FW_NORMAL, true);
    HGDIOBJ old_font = SelectObject(dc, regular);
    SetBkMode(dc, TRANSPARENT);
    SetTextColor(dc, RGB(0, 0, 0));
    TextOutW(dc, 20, 260, L"Hello", 5);
    wchar_t face[64] = {};
    GetTextFaceW(dc, 64, face);
    SIZE extent;
    GetTextExtentPoint32W(dc, L"Hello", 5, &extent);
    TEXTMETRICW tm;
    GetTextMetricsW(dc, &tm);
    SelectObject(dc, bold);
    TextOutW(dc, 140, 260, L"Hello", 5);
    SIZE bold_extent;
    GetTextExtentPoint32W(dc, L"Hello", 5, &bold_extent);
    SelectObject(dc, regular);
    TextOutW(dc, 260, 260, L"lll", 3);
    SelectObject(dc, italic);
    TextOutW(dc, 340, 260, L"lll", 3);
    SelectObject(dc, old_font);

    if (!reported) {
        reported = true;
        int dashes = 0;
        for (int x = 10; x < 210; x++) dashes += is(dc, x, 20, red);
        say("DASH %d\n", (int)(dashes > 100 && dashes < 190));
        say("CAPS %d %d %d %d\n", (int)is(dc, 70, 64, blue), (int)!is(dc, 123, 60, blue), (int)is(dc, 123, 90, blue),
            (int)is(dc, 70, 94, blue));
        say("JOINS %d %d %d\n", (int)is(dc, 200, 54, blue), (int)!is(dc, 330, 54, blue), (int)is(dc, 330, 59, blue));
        say("PIE %d %d %d\n", (int)is(dc, 95, 165, green), (int)is(dc, 45, 215, white), (int)is(dc, 45, 165, white));
        int upper = 0, lower = 0;
        for (int y = 140; y < 241; y++)
            for (int x = 140; x < 241; x++)
                if (is(dc, x, y, red)) { if (y < 188) upper++; else if (y > 192) lower++; }
        say("ARC %d %d\n", (int)(upper > 100), lower);
        say("CHORD %d %d\n", (int)is(dc, 310, 170, green), (int)is(dc, 310, 210, white));
        char name[64];
        WideCharToMultiByte(CP_UTF8, 0, face, -1, name, sizeof name, nullptr, nullptr);
        say("FONT %s %d %d %d %d\n", name, (int)extent.cx, (int)tm.tmAveCharWidth, (int)tm.tmHeight,
            (int)bold_extent.cx);
        int regular_ink, regular_columns, bold_ink, bold_columns;
        ink(dc, 20, 260, 70, 30, &regular_ink, &regular_columns);
        ink(dc, 140, 260, 70, 30, &bold_ink, &bold_columns);
        double upright = slant(dc, 260, 260, 60, 30), slanted = slant(dc, 340, 260, 60, 30);
        say("TEXT %d %d %d\n", (int)(regular_ink > 100), (int)(bold_ink > regular_ink + regular_ink / 5),
            (int)(slanted > upright + 1.5));
        PostMessageW(window, WM_CLOSE, 0, 0);
    }
    DeleteObject(dash);
    DeleteObject(flat);
    DeleteObject(round);
    DeleteObject(bevel);
    DeleteObject(red_pen);
    DeleteObject(green_brush);
    DeleteObject(regular);
    DeleteObject(bold);
    DeleteObject(italic);
    EndPaint(window, &ps);
}

static LRESULT CALLBACK window_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_PAINT: paint(window); return 0;
    case WM_DESTROY: PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE, PWSTR, int) {
    wchar_t path[MAX_PATH];
    DWORD n = GetModuleFileNameW(nullptr, path, MAX_PATH);
    while (n > 0 && path[n - 1] != L'\\') n--;
    int added = 0;
    static const wchar_t *files[] = {L"Inconsolata-Regular.ttf", L"Inconsolata-Bold.ttf"};
    for (const wchar_t *file : files) {
        wcscpy_s(path + n, MAX_PATH - n, file);
        added += AddFontResourceExW(path, FR_PRIVATE, nullptr);
    }
    say("ADDED %d\n", added);
    WNDCLASSW wc = {};
    wc.lpfnWndProc = window_proc;
    wc.hInstance = instance;
    wc.hCursor = LoadCursorW(nullptr, (LPCWSTR)IDC_ARROW);
    wc.lpszClassName = L"DjosDrawing";
    RegisterClassW(&wc);
    RECT r = {0, 0, 440, 320};
    AdjustWindowRect(&r, WS_OVERLAPPEDWINDOW, FALSE);
    HWND window = CreateWindowW(L"DjosDrawing", L"Drawing", WS_OVERLAPPEDWINDOW | WS_VISIBLE, 40, 40, r.right - r.left,
                                r.bottom - r.top, nullptr, nullptr, instance, nullptr);
    SetForegroundWindow(window);
    MSG message;
    while (GetMessageW(&message, nullptr, 0, 0) > 0) {
        TranslateMessage(&message);
        DispatchMessageW(&message);
    }
    say("DRAWING-EXIT\n");
    return 0;
}
