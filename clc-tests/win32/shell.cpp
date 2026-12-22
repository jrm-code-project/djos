// A shell's pieces (DJOS D162): OLE drag and drop (OleInitialize, RegisterDragDrop, DoDragDrop with an IDropSource,
// an IDropTarget and an IDataObject of the program's own, ReleaseStgMedium) carrying an ImageList drag image, an
// animated cursor (shell.ani as an ANICURSOR resource and as a file; DrawIconEx's steps), a class's cursor changed
// with SetClassLongPtr (GCLP_HCURSOR), GlobalAlloc's memory locked, and list views in icon view laid out down the
// columns (LVS_ALIGNLEFT) and in groups.  The start-up lines (up to SHOWN) are those Windows printed; DJOS's CLC-QEMU
// test win32-shell (clc/clc-programs-win32.lisp) then drags with the mouse through programs/win32-shell-test.lisp.
// build.bat makes shell.exe.
#include <windows.h>
#include <commctrl.h>
#include <ole2.h>
#include <stdio.h>

#pragma comment(linker, "/manifestdependency:\"type='win32' name='Microsoft.Windows.Common-Controls' version='6.0.0.0' processorArchitecture='amd64' publicKeyToken='6595b64144ccf1df' language='*'\"")

enum { ID_ALIGNED = 70, ID_GROUPED = 71 };

static HWND main_window, target_window, aligned, grouped;
static HINSTANCE instance;
static HIMAGELIST drag_images;
static HCURSOR spinner;
static int query_count, feedback_count;
static bool said_over;

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

// ---- the program's COM objects

// The thing dragged: CF_TEXT "Apple" in an HGLOBAL.
struct Data : IDataObject {
    LONG refs = 1;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IDataObject) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    HRESULT STDMETHODCALLTYPE GetData(FORMATETC *format, STGMEDIUM *medium) override {
        if (format->cfFormat != CF_TEXT || !(format->tymed & TYMED_HGLOBAL)) return DV_E_FORMATETC;
        HGLOBAL memory = GlobalAlloc(GMEM_MOVEABLE, 6);
        char *text = (char *)GlobalLock(memory);
        memcpy(text, "Apple", 6);
        GlobalUnlock(memory);
        medium->tymed = TYMED_HGLOBAL;
        medium->hGlobal = memory;
        medium->pUnkForRelease = nullptr;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE GetDataHere(FORMATETC *, STGMEDIUM *) override { return E_NOTIMPL; }
    HRESULT STDMETHODCALLTYPE QueryGetData(FORMATETC *format) override {
        return format->cfFormat == CF_TEXT ? S_OK : DV_E_FORMATETC;
    }
    HRESULT STDMETHODCALLTYPE GetCanonicalFormatEtc(FORMATETC *, FORMATETC *out) override {
        out->ptd = nullptr;
        return E_NOTIMPL;
    }
    HRESULT STDMETHODCALLTYPE SetData(FORMATETC *, STGMEDIUM *, BOOL) override { return E_NOTIMPL; }
    HRESULT STDMETHODCALLTYPE EnumFormatEtc(DWORD, IEnumFORMATETC **) override { return E_NOTIMPL; }
    HRESULT STDMETHODCALLTYPE DAdvise(FORMATETC *, DWORD, IAdviseSink *, DWORD *) override { return OLE_E_ADVISENOTSUPPORTED; }
    HRESULT STDMETHODCALLTYPE DUnadvise(DWORD) override { return OLE_E_ADVISENOTSUPPORTED; }
    HRESULT STDMETHODCALLTYPE EnumDAdvise(IEnumSTATDATA **) override { return OLE_E_ADVISENOTSUPPORTED; }
};

// The drag's source: Escape cancels, letting the left button go drops; the system's cursors.
struct Source : IDropSource {
    LONG refs = 1;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IDropSource) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    HRESULT STDMETHODCALLTYPE QueryContinueDrag(BOOL escape, DWORD keys) override {
        query_count++;
        if (escape) return DRAGDROP_S_CANCEL;
        if (!(keys & MK_LBUTTON)) return DRAGDROP_S_DROP;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE GiveFeedback(DWORD) override {
        feedback_count++;
        return DRAGDROP_S_USEDEFAULTCURSORS;
    }
};

// The target window's drop target: it copies text, showing the drag image meanwhile.
struct Target : IDropTarget {
    LONG refs = 1;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IDropTarget) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    static POINT corner_relative(POINTL point) {
        RECT box;
        GetWindowRect(main_window, &box);
        return {point.x - box.left, point.y - box.top};
    }
    HRESULT STDMETHODCALLTYPE DragEnter(IDataObject *data, DWORD keys, POINTL point, DWORD *effect) override {
        FORMATETC format = {CF_TEXT, nullptr, DVASPECT_CONTENT, -1, TYMED_HGLOBAL};
        bool text = data->QueryGetData(&format) == S_OK;
        say("ENTER %d %d %lu\n", (int)text, (int)(keys & MK_LBUTTON), *effect);
        POINT at = corner_relative(point);
        ImageList_DragEnter(main_window, at.x, at.y);
        said_over = false;
        *effect = text ? DROPEFFECT_COPY : DROPEFFECT_NONE;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE DragOver(DWORD, POINTL point, DWORD *effect) override {
        if (!said_over) say("OVER %lu\n", *effect);
        said_over = true;
        POINT at = corner_relative(point);
        ImageList_DragMove(at.x, at.y);
        *effect = DROPEFFECT_COPY;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE DragLeave() override {
        say("LEAVE\n");
        ImageList_DragLeave(main_window);
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE Drop(IDataObject *data, DWORD keys, POINTL, DWORD *effect) override {
        ImageList_DragLeave(main_window);
        FORMATETC format = {CF_TEXT, nullptr, DVASPECT_CONTENT, -1, TYMED_HGLOBAL};
        STGMEDIUM medium = {};
        HRESULT got = data->GetData(&format, &medium);
        char text[32] = "";
        if (got == S_OK) {
            const char *memory = (const char *)GlobalLock(medium.hGlobal);
            strcpy_s(text, sizeof text, memory);
            GlobalUnlock(medium.hGlobal);
            ReleaseStgMedium(&medium);
        }
        say("DROP %s %d %lu\n", text, (int)(keys & MK_LBUTTON), *effect);
        *effect = DROPEFFECT_COPY;
        return S_OK;
    }
};

static Data data;
static Source source;
static Target target;

// ---- windows

static LRESULT CALLBACK target_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    return DefWindowProcW(window, message, wparam, lparam);
}

static void drag() {
    ImageList_BeginDrag(drag_images, 0, 16, 16);
    DWORD effect = 12345;
    query_count = feedback_count = 0;
    HRESULT result = DoDragDrop(&data, &source, DROPEFFECT_COPY | DROPEFFECT_MOVE, &effect);
    ImageList_EndDrag();
    say("DODRAGDROP %lx %lu %d %d\n", (unsigned long)result, effect, (int)(query_count > 0), (int)(feedback_count > 0));
}

static LRESULT CALLBACK window_proc(HWND window, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_LBUTTONDOWN:
        // the thing: the red square
        if (LOWORD(lparam) < 140 && HIWORD(lparam) < 140) drag();
        return 0;
    case WM_PAINT: {
        PAINTSTRUCT paint;
        HDC dc = BeginPaint(window, &paint);
        RECT thing = {20, 20, 120, 120};
        HBRUSH red = CreateSolidBrush(RGB(255, 0, 0));
        FillRect(dc, &thing, red);
        DeleteObject(red);
        EndPaint(window, &paint);
        return 0;
    }
    case WM_DESTROY:
        say("REVOKE %lx\n", (unsigned long)RevokeDragDrop(target_window));
        PostQuitMessage(0);
        return 0;
    }
    return DefWindowProcW(window, message, wparam, lparam);
}

static RECT item_rect(HWND view, int k) {
    RECT rect = {};
    rect.left = LVIR_BOUNDS;
    SendMessageW(view, LVM_GETITEMRECT, k, (LPARAM)&rect);
    return rect;
}

static void add_items(HWND view, int count, const int *groups) {
    for (int k = 0; k < count; k++) {
        wchar_t name[16];
        swprintf_s(name, L"Thing %d", k);
        LVITEMW item = {};
        item.mask = LVIF_TEXT | LVIF_IMAGE | (groups ? LVIF_GROUPID : 0);
        item.iItem = k;
        item.pszText = name;
        item.iImage = 0;
        item.iGroupId = groups ? groups[k] : 0;
        SendMessageW(view, LVM_INSERTITEMW, 0, (LPARAM)&item);
    }
}

static unsigned color_at(HDC dc, int x, int y) {
    COLORREF c = GetPixel(dc, x, y);
    return (GetRValue(c) << 16) | (GetGValue(c) << 8) | GetBValue(c);
}

int WINAPI wWinMain(HINSTANCE instance_, HINSTANCE, PWSTR, int) {
    instance = instance_;
    INITCOMMONCONTROLSEX init = {sizeof init, ICC_LISTVIEW_CLASSES};
    InitCommonControlsEx(&init);

    // the animated cursor, from the resources and from the file; its two frames drawn
    spinner = LoadCursorW(instance, MAKEINTRESOURCEW(2));
    HCURSOR from_file = LoadCursorFromFileW(L"shell.ani");
    HCURSOR loaded = (HCURSOR)LoadImageW(nullptr, L"shell.ani", IMAGE_CURSOR, 0, 0, LR_LOADFROMFILE);
    ICONINFO info = {};
    GetIconInfo(spinner, &info);
    say("ANI %d %d %d %d %d %d\n", (int)(spinner != nullptr), (int)(from_file != nullptr), (int)(loaded != nullptr),
        (int)info.fIcon, (int)info.xHotspot, (int)info.yHotspot);
    if (info.hbmMask) DeleteObject(info.hbmMask);
    if (info.hbmColor) DeleteObject(info.hbmColor);
    HDC screen = GetDC(nullptr);
    HDC memory = CreateCompatibleDC(screen);
    HBITMAP canvas = CreateCompatibleBitmap(screen, 32, 32);
    HGDIOBJ before = SelectObject(memory, canvas);
    DrawIconEx(memory, 0, 0, spinner, 32, 32, 0, nullptr, DI_NORMAL);
    unsigned step0 = color_at(memory, 10, 10);
    DrawIconEx(memory, 0, 0, spinner, 32, 32, 1, nullptr, DI_NORMAL);
    unsigned step1 = color_at(memory, 10, 10);
    say("ANI-STEPS %06x %06x\n", step0, step1);
    SelectObject(memory, before);
    DeleteObject(canvas);
    DeleteDC(memory);
    ReleaseDC(nullptr, screen);

    // GlobalAlloc's memory
    HGLOBAL global = GlobalAlloc(GMEM_MOVEABLE | GMEM_ZEROINIT, 100);
    char *locked = (char *)GlobalLock(global);
    say("GLOBAL %d %d %d %d\n", (int)(locked != nullptr), (int)(locked && locked[99] == 0), (int)GlobalSize(global),
        (int)GlobalUnlock(global));
    GlobalFree(global);

    // OLE
    HRESULT ole = OleInitialize(nullptr);

    WNDCLASSW wc = {};
    wc.lpfnWndProc = window_proc;
    wc.hInstance = instance;
    wc.hCursor = LoadCursorW(nullptr, (LPCWSTR)IDC_ARROW);
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    wc.lpszClassName = L"DjosShell";
    ATOM atom = RegisterClassW(&wc);
    wc.lpfnWndProc = target_proc;
    wc.hbrBackground = (HBRUSH)GetStockObject(GRAY_BRUSH);
    wc.lpszClassName = L"DjosShellTarget";
    RegisterClassW(&wc);
    main_window = CreateWindowW(L"DjosShell", L"Shell", WS_OVERLAPPEDWINDOW | WS_CLIPCHILDREN, 20, 20, 640, 540,
                                nullptr, nullptr, instance, nullptr);
    target_window = CreateWindowW(L"DjosShellTarget", L"", WS_CHILD | WS_VISIBLE, 300, 20, 300, 180, main_window,
                                  nullptr, instance, nullptr);

    // the class's cursor, changed
    HCURSOR arrow = (HCURSOR)GetClassLongPtrW(main_window, GCLP_HCURSOR);
    HCURSOR old = (HCURSOR)SetClassLongPtrW(main_window, GCLP_HCURSOR, (LONG_PTR)spinner);
    say("CLASS %d %d %d %d %d\n", (int)(arrow == wc.hCursor), (int)(old == arrow),
        (int)((HCURSOR)GetClassLongPtrW(main_window, GCLP_HCURSOR) == spinner),
        (int)(GetClassLongPtrW(main_window, GCW_ATOM) == atom),
        (int)(GetClassLongPtrW(main_window, GCLP_HBRBACKGROUND) == COLOR_WINDOW + 1));

    // the drop target
    HRESULT registered = RegisterDragDrop(target_window, &target);
    HRESULT again = RegisterDragDrop(target_window, &target);
    say("OLE %lx %lx %lx\n", (unsigned long)ole, (unsigned long)registered, (unsigned long)again);

    // the drag image
    drag_images = ImageList_Create(32, 32, ILC_COLOR32, 1, 0);
    {
        DWORD *bits = new DWORD[32 * 32];
        for (int k = 0; k < 32 * 32; k++) bits[k] = 0xFF0000FF;              // blue
        HBITMAP bitmap = CreateBitmap(32, 32, 1, 32, bits);
        ImageList_Add(drag_images, bitmap, nullptr);
        DeleteObject(bitmap);
        delete[] bits;
    }
    // icon views: down the columns, and in groups
    HIMAGELIST icons = ImageList_Create(32, 32, ILC_COLOR32, 1, 0);
    {
        DWORD *bits = new DWORD[32 * 32];
        for (int k = 0; k < 32 * 32; k++) bits[k] = 0xFF00FF00;              // green
        HBITMAP bitmap = CreateBitmap(32, 32, 1, 32, bits);
        ImageList_Add(icons, bitmap, nullptr);
        DeleteObject(bitmap);
        delete[] bits;
    }
    aligned = CreateWindowExW(WS_EX_CLIENTEDGE, WC_LISTVIEWW, L"", WS_CHILD | WS_VISIBLE | LVS_ICON | LVS_ALIGNLEFT,
                              20, 220, 260, 170, main_window, (HMENU)ID_ALIGNED, instance, nullptr);
    SendMessageW(aligned, LVM_SETIMAGELIST, LVSIL_NORMAL, (LPARAM)icons);
    add_items(aligned, 4, nullptr);
    RECT a0 = item_rect(aligned, 0), a1 = item_rect(aligned, 1), a2 = item_rect(aligned, 2);
    say("ALIGNLEFT %d %d %d\n", (int)(a1.left == a0.left), (int)(a1.top > a0.top),
        (int)(a2.left > a0.left && a2.top == a0.top));
    grouped = CreateWindowExW(WS_EX_CLIENTEDGE, WC_LISTVIEWW, L"", WS_CHILD | WS_VISIBLE | LVS_ICON | LVS_SHAREIMAGELISTS,
                              300, 220, 300, 260, main_window, (HMENU)ID_GROUPED, instance, nullptr);
    SendMessageW(grouped, LVM_SETIMAGELIST, LVSIL_NORMAL, (LPARAM)icons);
    SendMessageW(grouped, LVM_ENABLEGROUPVIEW, TRUE, 0);
    static const wchar_t *headers[] = {L"Near", L"Far"};
    for (int g = 0; g < 2; g++) {
        LVGROUP group = {};
        group.cbSize = sizeof group;
        group.mask = LVGF_HEADER | LVGF_GROUPID;
        group.pszHeader = (LPWSTR)headers[g];
        group.iGroupId = g + 1;
        SendMessageW(grouped, LVM_INSERTGROUP, -1, (LPARAM)&group);
    }
    static const int groups[] = {1, 2, 1};
    add_items(grouped, 3, groups);
    RECT g0 = item_rect(grouped, 0), g1 = item_rect(grouped, 1), g2 = item_rect(grouped, 2);
    say("ICONGROUPS %d %d %d %d\n", (int)(g2.top == g0.top && g2.left > g0.left), (int)(g1.top > g0.bottom),
        (int)(g1.left == g0.left), (int)(g0.top > 8));

    ShowWindow(main_window, SW_SHOW);
    UpdateWindow(main_window);
    SetForegroundWindow(main_window);
    say("SHOWN\n");
    MSG message;
    while (GetMessageW(&message, nullptr, 0, 0) > 0) {
        TranslateMessage(&message);
        DispatchMessageW(&message);
    }
    OleUninitialize();
    say("SHELL-EXIT\n");
    return 0;
}
