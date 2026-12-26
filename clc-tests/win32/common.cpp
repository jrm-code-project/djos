// comctl32's list view, tree view, tab control and tooltips, controls inside controls, and GDI's pens, shapes,
// fonts and regions (DJOS D159).  A tab control holds its pages' controls as its own children: the Inner button
// on page One, a report list view on page Two; their WM_COMMAND and WM_NOTIFY go to the tab control, which the
// program subclasses to print them.  A tree view beside it, two tooltips (one for the Inner button, one for the
// tree view whose text is asked for by TTN_GETDISPINFO) and, below, an ellipse, a triangle, a thick line, large
// text, a fill through a clip rectangle and two overlapping panels.  IsDialogMessageW gives Tab, Shift+Tab and
// Escape their meanings.  DJOS's CLC-QEMU test win32-common-controls (clc/clc-programs-win32-controls.lisp) runs it, looks at
// the screen, clicks and types, and checks what it prints.  build.bat makes common.exe.
#include <windows.h>
#include <commctrl.h>
#include <stdio.h>

enum { ID_TAB = 60, ID_INNER = 61, ID_LIST = 62, ID_TREE = 63, ID_P1 = 70, ID_P2 = 71 };

static HWND main_window, tab, inner, list, tree, tips;
static HINSTANCE instance;
static WNDPROC tab_class_proc;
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

static void item_text(HTREEITEM item, char *out, int size) {
    wchar_t text[64] = {};
    TVITEMW tv = {};
    tv.mask = TVIF_TEXT | TVIF_HANDLE;
    tv.hItem = item;
    tv.pszText = text;
    tv.cchTextMax = 64;
    SendMessageW(tree, TVM_GETITEMW, 0, (LPARAM)&tv);
    WideCharToMultiByte(CP_UTF8, 0, text, -1, out, size, nullptr, nullptr);
}

// The tab control's subclass: what its children tell it.
static LRESULT CALLBACK tab_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    if (message == WM_COMMAND && LOWORD(wparam) == ID_INNER && HIWORD(wparam) == BN_CLICKED)
        say("INNER %d\n", (int)(GetParent((HWND)lparam) == window));
    if (message == WM_NOTIFY) {
        NMHDR *h = (NMHDR *)lparam;
        if (h->idFrom == ID_LIST) {
            if (h->code == LVN_ITEMCHANGED) {
                NMLISTVIEW *v = (NMLISTVIEW *)lparam;
                if ((v->uNewState & LVIS_SELECTED) && !(v->uOldState & LVIS_SELECTED))
                    say("LV SEL %d %d\n", v->iItem, (int)v->lParam);
            } else if (h->code == LVN_ITEMACTIVATE)
                say("LV ACTIVATE %d\n", ((NMITEMACTIVATE *)lparam)->iItem);
            else if (h->code == LVN_COLUMNCLICK)
                say("LV COLUMN %d\n", ((NMLISTVIEW *)lparam)->iSubItem);
        } else if (h->code == TTN_SHOW)
            say("TIP SHOW %d\n", (int)GetDlgCtrlID((HWND)h->idFrom));
    }
    return CallWindowProcW(tab_class_proc, window, message, wparam, lparam);
}

static LRESULT CALLBACK panel_proc(HWND panel, UINT message, WPARAM wparam, LPARAM lparam) {
    if (message == WM_PAINT) {
        PAINTSTRUCT ps;
        HDC dc = BeginPaint(panel, &ps);
        RECT r;
        GetClientRect(panel, &r);
        HBRUSH brush = CreateSolidBrush(GetDlgCtrlID(panel) == ID_P1 ? RGB(255, 0, 255) : RGB(0, 255, 255));
        FillRect(dc, &r, brush);
        DeleteObject(brush);
        EndPaint(panel, &ps);
        return 0;
    }
    return DefWindowProcW(panel, message, wparam, lparam);
}

static void paint(HWND window) {
    PAINTSTRUCT ps;
    HDC dc = BeginPaint(window, &ps);
    HBRUSH red = CreateSolidBrush(RGB(255, 0, 0)), green = CreateSolidBrush(RGB(0, 255, 0)),
           yellow = CreateSolidBrush(RGB(255, 255, 0));
    HGDIOBJ old_brush = SelectObject(dc, red), old_pen = SelectObject(dc, GetStockObject(BLACK_PEN));
    Ellipse(dc, 10, 240, 110, 300);
    SelectObject(dc, green);
    SelectObject(dc, GetStockObject(NULL_PEN));
    POINT triangle[] = {{130, 300}, {180, 240}, {230, 300}};
    Polygon(dc, triangle, 3);
    HPEN thick = CreatePen(PS_SOLID, 3, RGB(0, 0, 255));
    SelectObject(dc, thick);
    MoveToEx(dc, 250, 240, nullptr);
    LineTo(dc, 330, 300);
    HFONT big = CreateFontW(-32, 0, 0, 0, FW_BOLD, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 0, 0, L"Arial");
    HGDIOBJ old_font = SelectObject(dc, big);
    SetTextColor(dc, RGB(255, 0, 255));
    SetBkMode(dc, TRANSPARENT);
    TextOutW(dc, 340, 240, L"Big", 3);
    TEXTMETRICW tm;
    GetTextMetricsW(dc, &tm);
    IntersectClipRect(dc, 400, 240, 440, 260);
    RECT all = {390, 230, 470, 310};
    FillRect(dc, &all, yellow);
    SelectClipRgn(dc, nullptr);
    if (!reported) {
        reported = true;
        HRGN r1 = CreateRectRgn(0, 0, 10, 10), r2 = CreateRectRgn(5, 5, 15, 15), r3 = CreateRectRgn(0, 0, 1, 1);
        int or_type = CombineRgn(r3, r1, r2, RGN_OR);
        int in_or = PtInRegion(r3, 12, 12);
        int and_type = CombineRgn(r3, r1, r2, RGN_AND);
        RECT box;
        GetRgnBox(r3, &box);
        int diff_type = CombineRgn(r3, r1, r2, RGN_DIFF);
        int in_diff = PtInRegion(r3, 7, 7);
        say("RGN %d %d %d %d %d %d %d %d %d\n", or_type, in_or, and_type, (int)box.left, (int)box.top, (int)box.right,
            (int)box.bottom, diff_type, in_diff);
        DeleteObject(r1);
        DeleteObject(r2);
        DeleteObject(r3);
        say("PIXELS %06x %06x %06x %06x %06x\n", (unsigned)GetPixel(dc, 60, 270), (unsigned)GetPixel(dc, 180, 285),
            (unsigned)GetPixel(dc, 290, 270), (unsigned)GetPixel(dc, 420, 250), (unsigned)GetPixel(dc, 450, 280));
        say("TM %d\n", (int)(tm.tmHeight >= 30));
    }
    SelectObject(dc, old_font);
    SelectObject(dc, old_brush);
    SelectObject(dc, old_pen);
    DeleteObject(big);
    DeleteObject(thick);
    DeleteObject(red);
    DeleteObject(green);
    DeleteObject(yellow);
    EndPaint(window, &ps);
}

static HTREEITEM add(HTREEITEM parent, const wchar_t *text) {
    TVINSERTSTRUCTW is = {};
    is.hParent = parent;
    is.hInsertAfter = TVI_LAST;
    is.item.mask = TVIF_TEXT;
    is.item.pszText = (wchar_t *)text;
    return (HTREEITEM)SendMessageW(tree, TVM_INSERTITEMW, 0, (LPARAM)&is);
}

static void add_tool(HWND owner, HWND tool, const wchar_t *text) {
    TOOLINFOW ti = {};
    ti.cbSize = TTTOOLINFOW_V2_SIZE;
    ti.uFlags = TTF_IDISHWND | TTF_SUBCLASS;
    ti.hwnd = owner;
    ti.uId = (UINT_PTR)tool;
    ti.lpszText = (wchar_t *)text;
    SendMessageW(tips, TTM_ADDTOOLW, 0, (LPARAM)&ti);
}

static void create(HWND window) {
    main_window = window;
    tab = CreateWindowExW(0, WC_TABCONTROLW, L"", WS_CHILD | WS_VISIBLE | WS_TABSTOP | WS_CLIPSIBLINGS, 10, 10, 300, 220,
                          window, (HMENU)ID_TAB, instance, nullptr);
    TCITEMW tc = {};
    tc.mask = TCIF_TEXT;
    tc.pszText = (wchar_t *)L"One";
    SendMessageW(tab, TCM_INSERTITEMW, 0, (LPARAM)&tc);
    tc.pszText = (wchar_t *)L"Two";
    SendMessageW(tab, TCM_INSERTITEMW, 1, (LPARAM)&tc);
    tab_class_proc = (WNDPROC)SetWindowLongPtrW(tab, GWLP_WNDPROC, (LONG_PTR)tab_proc);
    inner = CreateWindowExW(0, L"BUTTON", L"&Inner", WS_CHILD | WS_VISIBLE | WS_TABSTOP, 20, 40, 100, 26, tab,
                            (HMENU)ID_INNER, instance, nullptr);
    list = CreateWindowExW(0, WC_LISTVIEWW, L"", WS_CHILD | WS_TABSTOP | WS_BORDER | LVS_REPORT | LVS_SINGLESEL | LVS_SHOWSELALWAYS,
                           10, 30, 280, 180, tab, (HMENU)ID_LIST, instance, nullptr);
    SendMessageW(list, LVM_SETEXTENDEDLISTVIEWSTYLE, LVS_EX_FULLROWSELECT, LVS_EX_FULLROWSELECT);
    LVCOLUMNW column = {};
    column.mask = LVCF_TEXT | LVCF_WIDTH;
    column.cx = 120;
    column.pszText = (wchar_t *)L"Name";
    SendMessageW(list, LVM_INSERTCOLUMNW, 0, (LPARAM)&column);
    column.cx = 80;
    column.pszText = (wchar_t *)L"Size";
    SendMessageW(list, LVM_INSERTCOLUMNW, 1, (LPARAM)&column);
    const wchar_t *names[] = {L"alpha", L"beta", L"gamma"}, *sizes[] = {L"1", L"22", L"333"};
    for (int k = 0; k < 3; k++) {
        LVITEMW item = {};
        item.mask = LVIF_TEXT | LVIF_PARAM;
        item.iItem = k;
        item.pszText = (wchar_t *)names[k];
        item.lParam = 100 + k;
        SendMessageW(list, LVM_INSERTITEMW, 0, (LPARAM)&item);
        item.mask = LVIF_TEXT;
        item.iSubItem = 1;
        item.pszText = (wchar_t *)sizes[k];
        SendMessageW(list, LVM_SETITEMTEXTW, k, (LPARAM)&item);
    }
    tree = CreateWindowExW(0, WC_TREEVIEWW, L"",
                           WS_CHILD | WS_VISIBLE | WS_TABSTOP | WS_BORDER | TVS_HASBUTTONS | TVS_LINESATROOT | TVS_SHOWSELALWAYS,
                           320, 10, 200, 200, window, (HMENU)ID_TREE, instance, nullptr);
    HTREEITEM fruits = add(TVI_ROOT, L"Fruits");
    add(fruits, L"Apple");
    add(fruits, L"Pear");
    HTREEITEM veg = add(TVI_ROOT, L"Veg");
    add(veg, L"Kale");
    tips = CreateWindowExW(WS_EX_TOPMOST, TOOLTIPS_CLASSW, nullptr, WS_POPUP | TTS_ALWAYSTIP, CW_USEDEFAULT, CW_USEDEFAULT,
                           CW_USEDEFAULT, CW_USEDEFAULT, window, nullptr, instance, nullptr);
    add_tool(tab, inner, L"Press me");
    add_tool(window, tree, LPSTR_TEXTCALLBACKW);
    CreateWindowExW(0, L"DjosPanel", L"", WS_CHILD | WS_VISIBLE | WS_BORDER | WS_CLIPSIBLINGS, 480, 240, 80, 60, window,
                    (HMENU)ID_P1, instance, nullptr);
    CreateWindowExW(0, L"DjosPanel", L"", WS_CHILD | WS_VISIBLE | WS_BORDER | WS_CLIPSIBLINGS, 520, 270, 70, 60, window,
                    (HMENU)ID_P2, instance, nullptr);
    say("CREATED %d %d %d %d\n", (int)SendMessageW(tab, TCM_GETITEMCOUNT, 0, 0), (int)SendMessageW(list, LVM_GETITEMCOUNT, 0, 0),
        (int)SendMessageW(tree, TVM_GETCOUNT, 0, 0), (int)SendMessageW(tips, TTM_GETTOOLCOUNT, 0, 0));
}

static LRESULT CALLBACK main_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_CREATE:
        create(window);
        return 0;
    case WM_PAINT:
        paint(window);
        return 0;
    case WM_NOTIFY: {
        NMHDR *h = (NMHDR *)lparam;
        char text[64];
        if (h->idFrom == ID_TAB && h->code == TCN_SELCHANGE) {
            int page = (int)SendMessageW(tab, TCM_GETCURSEL, 0, 0);
            ShowWindow(inner, page == 0 ? SW_SHOW : SW_HIDE);
            ShowWindow(list, page == 1 ? SW_SHOW : SW_HIDE);
            say("TAB %d\n", page);
        } else if (h->idFrom == ID_TREE && h->code == TVN_SELCHANGEDW) {
            item_text(((NMTREEVIEWW *)lparam)->itemNew.hItem, text, sizeof text);
            say("TREE SEL %s\n", text);
        } else if (h->idFrom == ID_TREE && h->code == TVN_ITEMEXPANDEDW) {
            NMTREEVIEWW *v = (NMTREEVIEWW *)lparam;
            item_text(v->itemNew.hItem, text, sizeof text);
            say("TREE EXPANDED %s %d\n", text, (int)(v->action == TVE_EXPAND));
        } else if (h->code == TTN_GETDISPINFOW) {
            ((NMTTDISPINFOW *)lparam)->lpszText = (wchar_t *)L"Tree tip";
            say("TIP ASKED %d\n", (int)GetDlgCtrlID((HWND)h->idFrom));
        } else if (h->code == TTN_SHOW)
            say("TIP SHOW %d\n", (int)GetDlgCtrlID((HWND)h->idFrom));
        return 0;
    }
    case WM_COMMAND:
        if (LOWORD(wparam) == IDCANCEL) {
            say("CANCEL\n");
            DestroyWindow(window);
            return 0;
        }
        break;
    case WM_DESTROY:
        PostQuitMessage(0);
        return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE hinstance, HINSTANCE, PWSTR, int) {
    instance = hinstance;
    INITCOMMONCONTROLSEX icc = {sizeof icc, ICC_LISTVIEW_CLASSES | ICC_TREEVIEW_CLASSES | ICC_TAB_CLASSES | ICC_BAR_CLASSES};
    InitCommonControlsEx(&icc);
    WNDCLASSEXW wc = {sizeof wc};
    wc.lpfnWndProc = main_proc;
    wc.hInstance = instance;
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    wc.lpszClassName = L"DjosCommon";
    RegisterClassExW(&wc);
    wc.lpfnWndProc = panel_proc;
    wc.lpszClassName = L"DjosPanel";
    RegisterClassExW(&wc);
    HWND window = CreateWindowExW(0, L"DjosCommon", L"Common", WS_OVERLAPPEDWINDOW | WS_CLIPCHILDREN | WS_VISIBLE,
                                  CW_USEDEFAULT, CW_USEDEFAULT, 620, 400, nullptr, nullptr, instance, nullptr);
    MSG msg;
    while (GetMessageW(&msg, nullptr, 0, 0) > 0)
        if (!IsDialogMessageW(window, &msg)) {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
    say("GONE %d %d\n", IsWindow(tab), IsWindow(tree));
    return 0;
}
