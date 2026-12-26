// A little explorer (DJOS D161): a tree view of places and a list view of things, grouped (Fruit, Tools), in report
// view and as tiles, a list view with two work areas, things dragged from the list onto a place in the tree (the
// list's drag image, the tree's drop highlight), a tree item dragged, a cursor from the program's resources
// (explorer.rc, explorer.cur), a tooltip with a link in it, and a SysLink control.  The start-up lines (up to SHOWN)
// are those Windows printed; DJOS's CLC-QEMU test win32-explorer (clc/clc-programs-win32-controls.lisp) then moves the mouse,
// drags and clicks through it with programs/win32-explorer-test.lisp.  build.bat makes explorer.exe.
#include <windows.h>
#include <commctrl.h>
#include <stdio.h>

#pragma comment(linker, "/manifestdependency:\"type='win32' name='Microsoft.Windows.Common-Controls' version='6.0.0.0' processorArchitecture='amd64' publicKeyToken='6595b64144ccf1df' language='*'\"")

enum { ID_LIST = 80, ID_TREE = 82, ID_AREAS = 85, ID_HELP = 91, ID_LINK = 92 };

static HWND main_window, list, tree, areas, help, link, tips;
static HINSTANCE instance;
static HCURSOR cursor;
static HIMAGELIST drag_images;
static int dragged = -1;
static bool said_over;
static HTREEITEM shed;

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

static HTREEITEM tree_add(HTREEITEM parent, const wchar_t *text) {
    TVINSERTSTRUCTW insert = {};
    insert.hParent = parent;
    insert.hInsertAfter = TVI_LAST;
    insert.item.mask = TVIF_TEXT;
    insert.item.pszText = (LPWSTR)text;
    return (HTREEITEM)SendMessageW(tree, TVM_INSERTITEMW, 0, (LPARAM)&insert);
}

static void tree_text(HTREEITEM item, char *out, int size) {
    wchar_t text[64] = {};
    TVITEMW tv = {};
    tv.mask = TVIF_TEXT;
    tv.hItem = item;
    tv.pszText = text;
    tv.cchTextMax = 64;
    SendMessageW(tree, TVM_GETITEMW, 0, (LPARAM)&tv);
    utf8(text, out, size);
}

static void list_text(int item, char *out, int size) {
    wchar_t text[64] = {};
    LVITEMW lv = {};
    lv.iSubItem = 0;
    lv.pszText = text;
    lv.cchTextMax = 64;
    SendMessageW(list, LVM_GETITEMTEXTW, item, (LPARAM)&lv);
    utf8(text, out, size);
}

static int insert_group(int id, const wchar_t *header) {
    LVGROUP group = {};
    group.cbSize = sizeof group;
    group.mask = LVGF_HEADER | LVGF_GROUPID;
    group.pszHeader = (LPWSTR)header;
    group.iGroupId = id;
    return (int)SendMessageW(list, LVM_INSERTGROUP, (WPARAM)-1, (LPARAM)&group);
}

static RECT item_rect(HWND view, int item) {
    RECT r = {};
    r.left = LVIR_BOUNDS;
    SendMessageW(view, LVM_GETITEMRECT, item, (LPARAM)&r);
    return r;
}

// The tree item under the client point X, Y of the main window, or NULL.
static HTREEITEM tree_item_at(int x, int y) {
    POINT p = {x, y};
    MapWindowPoints(main_window, tree, &p, 1);
    TVHITTESTINFO hit = {};
    hit.pt = p;
    return (HTREEITEM)SendMessageW(tree, TVM_HITTEST, 0, (LPARAM)&hit);
}

static LRESULT notify(NMHDR *h) {
    if (h->idFrom == ID_LIST && h->code == LVN_BEGINDRAG) {
        NMLISTVIEW *v = (NMLISTVIEW *)h;
        POINT origin = {};
        dragged = v->iItem;
        drag_images = (HIMAGELIST)SendMessageW(list, LVM_CREATEDRAGIMAGE, dragged, (LPARAM)&origin);
        say("BEGINDRAG %d %d\n", dragged, (int)(drag_images != nullptr));
        ImageList_BeginDrag(drag_images, 0, 0, 0);
        POINT p = v->ptAction;
        MapWindowPoints(list, main_window, &p, 1);
        ImageList_DragEnter(main_window, p.x, p.y);
        SetCapture(main_window);
        SetCursor(LoadCursorW(nullptr, (LPCWSTR)IDC_HAND));
        return 0;
    }
    if (h->idFrom == ID_TREE && h->code == TVN_BEGINDRAGW) {
        char text[64];
        tree_text(((NMTREEVIEWW *)h)->itemNew.hItem, text, sizeof text);
        say("TV BEGINDRAG %s\n", text);
        return 0;
    }
    if (h->code == TTN_LINKCLICK) { say("TIP LINK\n"); return 0; }
    if (h->idFrom == ID_LINK && (h->code == NM_CLICK || h->code == NM_RETURN)) {
        NMLINK *l = (NMLINK *)h;
        char url[128], id[64];
        utf8(l->item.szUrl, url, sizeof url);
        utf8(l->item.szID, id, sizeof id);
        say("SYSLINK %d %s %s\n", l->item.iLink, url[0] ? url : "-", id[0] ? id : "-");
        return 0;
    }
    return 0;
}

static LRESULT CALLBACK window_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_NOTIFY: return notify((NMHDR *)lparam);
    case WM_MOUSEMOVE: {
        int x = (short)LOWORD(lparam), y = (short)HIWORD(lparam);
        if (dragged >= 0) {
            ImageList_DragMove(x, y);
            HTREEITEM target = tree_item_at(x, y);
            ImageList_DragShowNolock(FALSE);
            SendMessageW(tree, TVM_SELECTITEM, TVGN_DROPHILITE, (LPARAM)target);
            ImageList_DragShowNolock(TRUE);
        } else if (!said_over) {
            said_over = true;
            say("OVER %d\n", (int)(GetCursor() == cursor));
        }
        return 0;
    }
    case WM_LBUTTONUP:
        if (dragged >= 0) {
            ImageList_DragLeave(main_window);
            ImageList_EndDrag();
            ImageList_Destroy(drag_images);
            ReleaseCapture();
            HTREEITEM target = (HTREEITEM)SendMessageW(tree, TVM_GETNEXTITEM, TVGN_DROPHILITE, 0);
            char thing[64], place[64];
            list_text(dragged, thing, sizeof thing);
            if (target) tree_text(target, place, sizeof place); else strcpy_s(place, "nowhere");
            say("DROP %s %s\n", thing, place);
            SendMessageW(tree, TVM_SELECTITEM, TVGN_DROPHILITE, 0);
            dragged = -1;
        }
        return 0;
    case WM_KEYDOWN:
        if (wparam == VK_ESCAPE) DestroyWindow(window);
        return 0;
    case WM_DESTROY: PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE instance_, HINSTANCE, PWSTR, int) {
    instance = instance_;
    INITCOMMONCONTROLSEX init = {sizeof init, ICC_LISTVIEW_CLASSES | ICC_TREEVIEW_CLASSES | ICC_BAR_CLASSES | ICC_LINK_CLASS};
    InitCommonControlsEx(&init);

    // the cursor from the resources
    cursor = LoadCursorW(instance, MAKEINTRESOURCEW(1));
    HCURSOR image = (HCURSOR)LoadImageW(instance, MAKEINTRESOURCEW(1), IMAGE_CURSOR, 0, 0, LR_DEFAULTCOLOR);
    ICONINFO info = {};
    GetIconInfo(cursor, &info);
    say("CURSOR %d %d %d %d %d %d\n", (int)(cursor != nullptr), (int)(image != nullptr), (int)info.fIcon,
        (int)info.xHotspot, (int)info.yHotspot, (int)(LoadCursorW(nullptr, (LPCWSTR)IDC_HAND) != nullptr));
    if (info.hbmMask) DeleteObject(info.hbmMask);
    if (info.hbmColor) DeleteObject(info.hbmColor);

    WNDCLASSW wc = {};
    wc.lpfnWndProc = window_proc;
    wc.hInstance = instance;
    wc.hCursor = cursor;
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    wc.lpszClassName = L"DjosExplorer";
    RegisterClassW(&wc);
    main_window = CreateWindowW(L"DjosExplorer", L"Explorer", WS_OVERLAPPEDWINDOW | WS_CLIPCHILDREN, 20, 20, 660, 470,
                                nullptr, nullptr, instance, nullptr);

    // the places
    tree = CreateWindowExW(WS_EX_CLIENTEDGE, WC_TREEVIEWW, L"",
                           WS_CHILD | WS_VISIBLE | TVS_HASLINES | TVS_LINESATROOT | TVS_HASBUTTONS | TVS_SHOWSELALWAYS,
                           10, 10, 170, 200, main_window, (HMENU)ID_TREE, instance, nullptr);
    HTREEITEM desktop = tree_add(TVI_ROOT, L"Desktop");
    tree_add(desktop, L"Fruit bin");
    shed = tree_add(desktop, L"Tool shed");
    SendMessageW(tree, TVM_EXPAND, TVE_EXPAND, (LPARAM)desktop);

    // the things, in groups
    list = CreateWindowExW(WS_EX_CLIENTEDGE, WC_LISTVIEWW, L"", WS_CHILD | WS_VISIBLE | LVS_REPORT | LVS_SHOWSELALWAYS,
                           190, 10, 440, 260, main_window, (HMENU)ID_LIST, instance, nullptr);
    SendMessageW(list, LVM_SETIMAGELIST, LVSIL_SMALL, (LPARAM)squares(16));
    SendMessageW(list, LVM_SETIMAGELIST, LVSIL_NORMAL, (LPARAM)squares(32));
    LVCOLUMNW column = {};
    column.mask = LVCF_TEXT | LVCF_WIDTH;
    column.cx = 150;
    column.pszText = (LPWSTR)L"Name";
    SendMessageW(list, LVM_INSERTCOLUMNW, 0, (LPARAM)&column);
    column.cx = 100;
    column.pszText = (LPWSTR)L"Kind";
    SendMessageW(list, LVM_INSERTCOLUMNW, 1, (LPARAM)&column);
    int enabled = (int)SendMessageW(list, LVM_ENABLEGROUPVIEW, TRUE, 0);
    int fruit = insert_group(1, L"Fruit"), tools = insert_group(2, L"Tools");
    say("GROUPVIEW %d %d %d %d\n", enabled, fruit, tools, (int)SendMessageW(list, LVM_ISGROUPVIEWENABLED, 0, 0));
    static const struct { const wchar_t *name, *kind; int group, image; } things[] = {
        {L"Apple", L"fruit", 1, 0}, {L"Hammer", L"tool", 2, 2}, {L"Pear", L"fruit", 1, 1}, {L"Saw", L"tool", 2, 2}};
    for (int k = 0; k < 4; k++) {
        LVITEMW item = {};
        item.mask = LVIF_TEXT | LVIF_IMAGE | LVIF_GROUPID;
        item.iItem = k;
        item.pszText = (LPWSTR)things[k].name;
        item.iImage = things[k].image;
        item.iGroupId = things[k].group;
        SendMessageW(list, LVM_INSERTITEMW, 0, (LPARAM)&item);
        item.mask = LVIF_TEXT;
        item.iSubItem = 1;
        item.pszText = (LPWSTR)things[k].kind;
        SendMessageW(list, LVM_SETITEMTEXTW, k, (LPARAM)&item);
    }
    RECT apple = item_rect(list, 0), hammer = item_rect(list, 1), pear = item_rect(list, 2), saw = item_rect(list, 3);
    int row = apple.bottom - apple.top;
    say("GROUPS %d %d %d %d\n", (int)SendMessageW(list, LVM_GETGROUPCOUNT, 0, 0), (int)SendMessageW(list, LVM_HASGROUP, 2, 0),
        (int)(apple.top < pear.top && pear.top < hammer.top && hammer.top < saw.top),
        (int)(hammer.top - pear.bottom >= row));
    wchar_t header[32] = {};
    LVGROUP group = {};
    group.cbSize = sizeof group;
    group.mask = LVGF_HEADER;
    group.pszHeader = header;
    group.cchHeader = 32;
    SendMessageW(list, LVM_GETGROUPINFO, 2, (LPARAM)&group);
    char header8[32];
    utf8(header, header8, sizeof header8);
    say("GROUP %s\n", header8);

    // tiles, without the groups, then back
    SendMessageW(list, LVM_ENABLEGROUPVIEW, FALSE, 0);
    int tiled = (int)SendMessageW(list, LVM_SETVIEW, LV_VIEW_TILE, 0);
    LVTILEVIEWINFO tile = {};
    tile.cbSize = sizeof tile;
    tile.dwMask = LVTVIM_TILESIZE | LVTVIM_COLUMNS;
    tile.dwFlags = LVTVIF_FIXEDSIZE;
    tile.sizeTile = {200, 50};
    tile.cLines = 1;
    int sized = (int)SendMessageW(list, LVM_SETTILEVIEWINFO, 0, (LPARAM)&tile);
    UINT columns[] = {1};
    LVTILEINFO tile_info = {};
    tile_info.cbSize = sizeof tile_info;
    tile_info.iItem = 0;
    tile_info.cColumns = 1;
    tile_info.puColumns = columns;
    int informed = (int)SendMessageW(list, LVM_SETTILEINFO, 0, (LPARAM)&tile_info);
    RECT first = item_rect(list, 0);
    say("TILE %d %d %d %d %d %d\n", tiled, sized, informed, (int)SendMessageW(list, LVM_GETVIEW, 0, 0),
        (int)(first.right - first.left), (int)(first.bottom - first.top));
    SendMessageW(list, LVM_SETVIEW, LV_VIEW_DETAILS, 0);
    SendMessageW(list, LVM_ENABLEGROUPVIEW, TRUE, 0);

    // two work areas
    areas = CreateWindowExW(WS_EX_CLIENTEDGE, WC_LISTVIEWW, L"", WS_CHILD | WS_VISIBLE | LVS_ICON,
                            190, 280, 440, 100, main_window, (HMENU)ID_AREAS, instance, nullptr);
    RECT work[2] = {{0, 0, 200, 90}, {220, 0, 420, 90}};
    SendMessageW(areas, LVM_SETWORKAREAS, 2, (LPARAM)work);
    UINT count = 0;
    SendMessageW(areas, LVM_GETNUMBEROFWORKAREAS, 0, (LPARAM)&count);
    RECT back[2] = {};
    SendMessageW(areas, LVM_GETWORKAREAS, 2, (LPARAM)back);
    say("WORKAREAS %u %d %d\n", count, (int)back[1].left, (int)back[1].right);

    // a button with a tooltip that has a link, and a SysLink control
    help = CreateWindowW(L"BUTTON", L"Help", WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON, 10, 230, 80, 26, main_window,
                         (HMENU)ID_HELP, instance, nullptr);
    tips = CreateWindowExW(WS_EX_TOPMOST, TOOLTIPS_CLASSW, nullptr, WS_POPUP | TTS_ALWAYSTIP | TTS_NOPREFIX,
                           CW_USEDEFAULT, CW_USEDEFAULT, CW_USEDEFAULT, CW_USEDEFAULT, main_window, nullptr, instance, nullptr);
    TTTOOLINFOW tool = {};
    tool.cbSize = sizeof tool;
    tool.uFlags = TTF_IDISHWND | TTF_SUBCLASS | TTF_PARSELINKS;
    tool.hwnd = main_window;
    tool.uId = (UINT_PTR)help;
    tool.lpszText = (LPWSTR)L"Read <a>the manual</a> first";
    say("TIP %d\n", (int)SendMessageW(tips, TTM_ADDTOOLW, 0, (LPARAM)&tool));
    link = CreateWindowExW(0, WC_LINK, L"See <a href=\"https://example.com/\">example</a> or <a id=\"two\">two</a>",
                           WS_CHILD | WS_VISIBLE | WS_TABSTOP, 10, 270, 170, 20, main_window, (HMENU)ID_LINK, instance, nullptr);
    LITEM litem = {};
    litem.mask = LIF_ITEMINDEX | LIF_URL | LIF_ITEMID;
    litem.iLink = 1;
    SendMessageW(link, LM_GETITEM, 0, (LPARAM)&litem);
    char id8[64];
    utf8(litem.szID, id8, sizeof id8);
    say("LINK %d %s %d\n", (int)(link != nullptr), id8, (int)(SendMessageW(link, LM_GETIDEALHEIGHT, 0, 0) > 0));

    ShowWindow(main_window, SW_SHOW);
    UpdateWindow(main_window);
    SetForegroundWindow(main_window);
    say("SHOWN\n");
    MSG message;
    while (GetMessageW(&message, nullptr, 0, 0) > 0) {
        TranslateMessage(&message);
        DispatchMessageW(&message);
    }
    say("EXPLORER-EXIT\n");
    return 0;
}
