// comctl32's image lists, list view views, state images, label editing, virtual and owner-drawn list views,
// NM_CUSTOMDRAW, tree view lines, images, checkboxes and callbacks, an owner-drawn tab control, and a balloon tooltip
// with a title, several lines and delays (DJOS D160).  The start-up lines (up to the first paint's) are those Windows
// printed; DJOS's CLC-QEMU test win32-views (clc/clc-programs-win32-controls.lisp) then clicks and types through it with
// programs/win32-views-test.lisp.  build.bat makes views.exe.
#include <windows.h>
#include <commctrl.h>
#include <stdio.h>

// comctl32 version 6, which has LVM_SETVIEW and LVM_GETVIEW
#pragma comment(linker, "/manifestdependency:\"type='win32' name='Microsoft.Windows.Common-Controls' version='6.0.0.0' processorArchitecture='amd64' publicKeyToken='6595b64144ccf1df' language='*'\"")

enum { ID_LIST = 80, ID_VLIST = 81, ID_TREE = 82, ID_TAB = 83, ID_VIEW = 90 };

static HWND main_window, list, vlist, tree, tab, view_button, tips;
static HINSTANCE instance;
static bool said_prepaint, said_item, said_asked, said_hint, said_tree_asked, said_tab, said_od0, said_od999;

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

static void utf8(const wchar_t *text, char *out, int size) {
    if (!text) { strcpy_s(out, size, "(null)"); return; }
    WideCharToMultiByte(CP_UTF8, 0, text, -1, out, size, nullptr, nullptr);
}

// An image list of SIZE-pixel squares: red, green, blue.
static HIMAGELIST squares(int size) {
    HIMAGELIST images = ImageList_Create(size, size, ILC_COLOR32, 3, 0);
    static const COLORREF colors[] = {RGB(255, 0, 0), RGB(0, 255, 0), RGB(0, 0, 255)};
    for (COLORREF color : colors) {
        DWORD *bits = new DWORD[size * size];
        for (int k = 0; k < size * size; k++)
            bits[k] = 0xFF000000 | (GetRValue(color) << 16) | (GetGValue(color) << 8) | GetBValue(color);
        HBITMAP bitmap = CreateBitmap(size, size, 1, 32, bits);
        ImageList_Add(images, bitmap, nullptr);
        DeleteObject(bitmap);
        delete[] bits;
    }
    return images;
}

static LRESULT list_notify(NMHDR *h) {
    switch (h->code) {
    case LVN_ITEMCHANGED: {
        NMLISTVIEW *v = (NMLISTVIEW *)h;
        if ((v->uNewState & LVIS_STATEIMAGEMASK) != (v->uOldState & LVIS_STATEIMAGEMASK) && v->uOldState & LVIS_STATEIMAGEMASK)
            say("CHECK %d %d\n", v->iItem, (int)((v->uNewState & LVIS_STATEIMAGEMASK) >> 12));
        return 0;
    }
    case LVN_BEGINLABELEDITW: say("BEGIN %d\n", ((NMLVDISPINFOW *)h)->item.iItem); return FALSE;
    case LVN_ENDLABELEDITW: {
        NMLVDISPINFOW *d = (NMLVDISPINFOW *)h;
        char text[64];
        utf8(d->item.pszText, text, sizeof text);
        say("END %d %s\n", d->item.iItem, text);
        return TRUE;
    }
    case LVN_GETDISPINFOW: {
        NMLVDISPINFOW *d = (NMLVDISPINFOW *)h;
        if (d->item.mask & LVIF_TEXT && d->item.iSubItem == 1) {
            swprintf_s(d->item.pszText, d->item.cchTextMax, L"sub %d", d->item.iItem);
            if (!said_asked) { said_asked = true; say("LV ASKED\n"); }
        }
        return 0;
    }
    case NM_CUSTOMDRAW: {
        NMLVCUSTOMDRAW *c = (NMLVCUSTOMDRAW *)h;
        if (c->nmcd.dwDrawStage == CDDS_PREPAINT) {
            if (!said_prepaint) { said_prepaint = true; say("CD PREPAINT\n"); }
            return CDRF_NOTIFYITEMDRAW;
        }
        if (c->nmcd.dwDrawStage == CDDS_ITEMPREPAINT && c->nmcd.dwItemSpec == 1) {
            if (!said_item) { said_item = true; say("CD ITEM\n"); }
            c->clrText = RGB(255, 0, 0);
        }
        return CDRF_DODEFAULT;
    }
    }
    return 0;
}

static LRESULT vlist_notify(NMHDR *h) {
    switch (h->code) {
    case LVN_ODCACHEHINT: {
        NMLVCACHEHINT *c = (NMLVCACHEHINT *)h;
        if (!said_hint) { said_hint = true; say("HINT %d %d\n", c->iFrom, c->iTo > 0); }
        return 0;
    }
    case LVN_GETDISPINFOW: {
        NMLVDISPINFOW *d = (NMLVDISPINFOW *)h;
        if (d->item.mask & LVIF_TEXT) swprintf_s(d->item.pszText, d->item.cchTextMax, L"Row %d", d->item.iItem);
        return 0;
    }
    case LVN_ITEMCHANGED: {
        NMLISTVIEW *v = (NMLISTVIEW *)h;
        if (v->iItem >= 0 && v->uNewState & LVIS_SELECTED && !(v->uOldState & LVIS_SELECTED)) say("VSEL %d\n", v->iItem);
        return 0;
    }
    }
    return 0;
}

static LRESULT tree_notify(NMHDR *h) {
    switch (h->code) {
    case TVN_GETDISPINFOW: {
        NMTVDISPINFOW *d = (NMTVDISPINFOW *)h;
        if (d->item.mask & TVIF_TEXT) {
            wcscpy_s(d->item.pszText, d->item.cchTextMax, L"Called");
            if (!said_tree_asked) { said_tree_asked = true; say("TV ASKED\n"); }
        }
        return 0;
    }
    case TVN_BEGINLABELEDITW: return FALSE;
    case TVN_ENDLABELEDITW: {
        NMTVDISPINFOW *d = (NMTVDISPINFOW *)h;
        char text[64];
        utf8(d->item.pszText, text, sizeof text);
        say("TV END %s\n", text);
        return TRUE;
    }
    }
    return 0;
}

static void draw_item(DRAWITEMSTRUCT *d) {
    if (d->CtlID == ID_VLIST) {
        if (d->itemID == 0 && !said_od0) { said_od0 = true; say("OD 0 %d\n", (int)(d->CtlType == ODT_LISTVIEW)); }
        if (d->itemID == 999 && !said_od999) { said_od999 = true; say("OD 999\n"); }
        HBRUSH brush = CreateSolidBrush(d->itemState & ODS_SELECTED ? RGB(0, 255, 255) : RGB(255, 255, 255));
        FillRect(d->hDC, &d->rcItem, brush);
        DeleteObject(brush);
        wchar_t text[32];
        int n = swprintf_s(text, L"Row %d", (int)d->itemID);
        SetBkMode(d->hDC, TRANSPARENT);
        TextOutW(d->hDC, d->rcItem.left + 4, d->rcItem.top, text, n);
    } else if (d->CtlID == ID_TAB) {
        if (d->itemID == 0 && !said_tab) { said_tab = true; say("TAB DRAW 0 %d\n", (int)(d->CtlType == ODT_TAB)); }
        HBRUSH brush = CreateSolidBrush(d->itemID == 0 ? RGB(255, 255, 0) : RGB(255, 0, 255));
        FillRect(d->hDC, &d->rcItem, brush);
        DeleteObject(brush);
    }
}

static LRESULT CALLBACK window_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_NOTIFY: {
        NMHDR *h = (NMHDR *)lparam;
        LRESULT result = h->idFrom == ID_LIST ? list_notify(h) : h->idFrom == ID_VLIST ? vlist_notify(h)
                       : h->idFrom == ID_TREE ? tree_notify(h) : 0;
        return result;
    }
    case WM_DRAWITEM: draw_item((DRAWITEMSTRUCT *)lparam); return TRUE;
    case WM_COMMAND:
        if (LOWORD(wparam) == ID_VIEW) {
            static const int order[] = {LV_VIEW_ICON, LV_VIEW_SMALLICON, LV_VIEW_LIST, LV_VIEW_DETAILS};
            static int next;
            SendMessageW(list, LVM_SETVIEW, order[next++ % 4], 0);
            say("VIEW %d\n", (int)SendMessageW(list, LVM_GETVIEW, 0, 0));
        } else if (LOWORD(wparam) == IDCANCEL)
            DestroyWindow(window);
        return 0;
    case WM_DESTROY: PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

static HWND make(const wchar_t *klass, const wchar_t *text, DWORD style, int x, int y, int width, int height, int id) {
    return CreateWindowExW(0, klass, text, WS_CHILD | WS_VISIBLE | WS_TABSTOP | style, x, y, width, height, main_window,
                           (HMENU)(INT_PTR)id, instance, nullptr);
}

int WINAPI wWinMain(HINSTANCE hinstance, HINSTANCE, PWSTR, int) {
    instance = hinstance;
    INITCOMMONCONTROLSEX icc = {sizeof icc, ICC_LISTVIEW_CLASSES | ICC_TREEVIEW_CLASSES | ICC_TAB_CLASSES | ICC_BAR_CLASSES};
    InitCommonControlsEx(&icc);
    WNDCLASSW wc = {};
    wc.lpfnWndProc = window_proc;
    wc.hInstance = instance;
    wc.hCursor = LoadCursorW(nullptr, (LPCWSTR)IDC_ARROW);
    wc.hbrBackground = (HBRUSH)(COLOR_BTNFACE + 1);
    wc.lpszClassName = L"DjosViews";
    RegisterClassW(&wc);
    RECT r = {0, 0, 520, 320};
    AdjustWindowRect(&r, WS_OVERLAPPEDWINDOW, FALSE);
    main_window = CreateWindowW(L"DjosViews", L"Views", WS_OVERLAPPEDWINDOW, 40, 40, r.right - r.left, r.bottom - r.top,
                                nullptr, nullptr, instance, nullptr);

    // a report list view: images, checkboxes, label editing, a subitem asked for, custom drawing
    list = make(WC_LISTVIEWW, L"", WS_BORDER | LVS_REPORT | LVS_EDITLABELS | LVS_SHOWSELALWAYS | LVS_SINGLESEL,
                10, 10, 250, 130, ID_LIST);
    SendMessageW(list, LVM_SETEXTENDEDLISTVIEWSTYLE, LVS_EX_CHECKBOXES, LVS_EX_CHECKBOXES);
    HIMAGELIST small_images = squares(16), large_images = squares(32);
    SendMessageW(list, LVM_SETIMAGELIST, LVSIL_SMALL, (LPARAM)small_images);
    SendMessageW(list, LVM_SETIMAGELIST, LVSIL_NORMAL, (LPARAM)large_images);
    say("IMAGES %d %d\n", ImageList_GetImageCount(small_images), ImageList_GetImageCount(large_images));
    LVCOLUMNW column = {LVCF_TEXT | LVCF_WIDTH};
    column.cx = 120;
    column.pszText = (LPWSTR)L"Name";
    SendMessageW(list, LVM_INSERTCOLUMNW, 0, (LPARAM)&column);
    column.pszText = (LPWSTR)L"More";
    column.cx = 100;
    SendMessageW(list, LVM_INSERTCOLUMNW, 1, (LPARAM)&column);
    static const wchar_t *names[] = {L"red", L"green", L"blue"};
    for (int k = 0; k < 3; k++) {
        LVITEMW item = {LVIF_TEXT | LVIF_IMAGE};
        item.iItem = k;
        item.pszText = (LPWSTR)names[k];
        item.iImage = k;
        SendMessageW(list, LVM_INSERTITEMW, 0, (LPARAM)&item);
        item.mask = LVIF_TEXT;
        item.iSubItem = 1;
        item.pszText = LPSTR_TEXTCALLBACKW;
        SendMessageW(list, LVM_SETITEMW, 0, (LPARAM)&item);
    }
    say("VIEW-START %d\n", (int)SendMessageW(list, LVM_GETVIEW, 0, 0));

    // a virtual, owner-drawn list view of 1000 rows
    vlist = make(WC_LISTVIEWW, L"", WS_BORDER | LVS_REPORT | LVS_OWNERDATA | LVS_OWNERDRAWFIXED | LVS_SINGLESEL
                 | LVS_NOCOLUMNHEADER, 270, 10, 240, 130, ID_VLIST);
    column.pszText = (LPWSTR)L"Row";
    column.cx = 200;
    SendMessageW(vlist, LVM_INSERTCOLUMNW, 0, (LPARAM)&column);
    SendMessageW(vlist, LVM_SETITEMCOUNT, 1000, 0);
    say("ITEMCOUNT %d\n", (int)SendMessageW(vlist, LVM_GETITEMCOUNT, 0, 0));

    // a tree view with lines, images, checkboxes, an item whose text is asked for, label editing
    tree = make(WC_TREEVIEWW, L"", WS_BORDER | TVS_HASLINES | TVS_HASBUTTONS | TVS_LINESATROOT | TVS_EDITLABELS
                | TVS_CHECKBOXES | TVS_SHOWSELALWAYS, 10, 150, 200, 150, ID_TREE);
    SendMessageW(tree, TVM_SETIMAGELIST, TVSIL_NORMAL, (LPARAM)squares(16));
    TVINSERTSTRUCTW insert = {};
    insert.hParent = TVI_ROOT;
    insert.hInsertAfter = TVI_LAST;
    insert.item.mask = TVIF_TEXT | TVIF_IMAGE | TVIF_SELECTEDIMAGE;
    insert.item.pszText = (LPWSTR)L"Animals";
    HTREEITEM animals = (HTREEITEM)SendMessageW(tree, TVM_INSERTITEMW, 0, (LPARAM)&insert);
    insert.hParent = animals;
    insert.item.pszText = (LPWSTR)L"Cat";
    insert.item.iImage = insert.item.iSelectedImage = 1;
    SendMessageW(tree, TVM_INSERTITEMW, 0, (LPARAM)&insert);
    insert.item.pszText = LPSTR_TEXTCALLBACKW;
    insert.item.iImage = insert.item.iSelectedImage = 2;
    SendMessageW(tree, TVM_INSERTITEMW, 0, (LPARAM)&insert);
    insert.hParent = TVI_ROOT;
    insert.item.pszText = (LPWSTR)L"Plants";
    insert.item.iImage = insert.item.iSelectedImage = 1;
    SendMessageW(tree, TVM_INSERTITEMW, 0, (LPARAM)&insert);
    SendMessageW(tree, TVM_EXPAND, TVE_EXPAND, (LPARAM)animals);

    // an owner-drawn tab control
    tab = make(WC_TABCONTROLW, L"", TCS_OWNERDRAWFIXED, 220, 150, 200, 60, ID_TAB);
    TCITEMW tc = {TCIF_TEXT};
    tc.pszText = (LPWSTR)L"First";
    SendMessageW(tab, TCM_INSERTITEMW, 0, (LPARAM)&tc);
    tc.pszText = (LPWSTR)L"Second";
    SendMessageW(tab, TCM_INSERTITEMW, 1, (LPARAM)&tc);

    // the View button, and its balloon tip: a title, several lines, a short initial delay
    view_button = make(L"BUTTON", L"View", BS_PUSHBUTTON, 220, 230, 80, 24, ID_VIEW);
    tips = CreateWindowExW(WS_EX_TOPMOST, TOOLTIPS_CLASSW, nullptr, WS_POPUP | TTS_ALWAYSTIP | TTS_BALLOON, CW_USEDEFAULT,
                           CW_USEDEFAULT, CW_USEDEFAULT, CW_USEDEFAULT, main_window, nullptr, instance, nullptr);
    TTTOOLINFOW tool = {sizeof tool, TTF_IDISHWND | TTF_SUBCLASS, main_window, (UINT_PTR)view_button};
    tool.lpszText = (LPWSTR)L"Shows the list view another way, each click the next of four views";
    SendMessageW(tips, TTM_ADDTOOLW, 0, (LPARAM)&tool);
    SendMessageW(tips, TTM_SETMAXTIPWIDTH, 0, 160);
    SendMessageW(tips, TTM_SETTITLEW, TTI_INFO, (LPARAM)L"View");
    SendMessageW(tips, TTM_SETDELAYTIME, TTDT_INITIAL, 300);
    say("DELAYS %d %d\n", (int)SendMessageW(tips, TTM_GETDELAYTIME, TTDT_INITIAL, 0),
        (int)SendMessageW(tips, TTM_GETMAXTIPWIDTH, 0, 0));

    ShowWindow(main_window, SW_SHOW);
    UpdateWindow(main_window);
    say("SHOWN\n");
    MSG message;
    while (GetMessageW(&message, nullptr, 0, 0) > 0) {
        if (IsDialogMessageW(main_window, &message)) continue;
        TranslateMessage(&message);
        DispatchMessageW(&message);
    }
    say("VIEWS-EXIT\n");
    return 0;
}
