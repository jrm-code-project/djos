// A shell's pieces (DJOS D162): OLE drag and drop (OleInitialize, RegisterDragDrop, DoDragDrop with an IDropSource,
// an IDropTarget and an IDataObject of the program's own, ReleaseStgMedium) carrying an ImageList drag image, an
// animated cursor (shell.ani as an ANICURSOR resource and as a file; DrawIconEx's steps), a class's cursor changed
// with SetClassLongPtr (GCLP_HCURSOR), GlobalAlloc's memory locked, and list views in icon view laid out down the
// columns (LVS_ALIGNLEFT) and in groups.  D163: the clipboard (text made from text, a registered format, an EDIT
// control's cut, copy and paste), OLE's clipboard over it, the Shell's drag image helper (CoCreateInstance of
// CLSID_DragDropHelper) and collapsible list view groups.  The start-up lines (up to SHOWN) are those Windows printed; DJOS's CLC-QEMU
// test win32-shell (clc/clc-programs-win32-controls.lisp) then drags with the mouse through programs/win32-shell-test.lisp.
// build.bat makes shell.exe.
#include <windows.h>
#include <commctrl.h>
#include <ole2.h>
#include <shlobj.h>
#include <stdio.h>

#pragma comment(linker, "/manifestdependency:\"type='win32' name='Microsoft.Windows.Common-Controls' version='6.0.0.0' processorArchitecture='amd64' publicKeyToken='6595b64144ccf1df' language='*'\"")

enum { ID_ALIGNED = 70, ID_GROUPED = 71, ID_KIWI = 72 };

static HWND main_window, target_window, aligned, grouped;
static HINSTANCE instance;
static HIMAGELIST drag_images;
static HCURSOR spinner;
static HWND kiwi;
static IDropTargetHelper *shown_helper;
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
    // D163: the drag image helper keeps its image in the data object; this one lets it go
    HRESULT STDMETHODCALLTYPE SetData(FORMATETC *, STGMEDIUM *medium, BOOL release) override {
        if (release) ReleaseStgMedium(medium);
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE EnumFormatEtc(DWORD direction, IEnumFORMATETC **out) override;
    HRESULT STDMETHODCALLTYPE DAdvise(FORMATETC *, DWORD, IAdviseSink *, DWORD *) override { return OLE_E_ADVISENOTSUPPORTED; }
    HRESULT STDMETHODCALLTYPE DUnadvise(DWORD) override { return OLE_E_ADVISENOTSUPPORTED; }
    HRESULT STDMETHODCALLTYPE EnumDAdvise(IEnumSTATDATA **) override { return OLE_E_ADVISENOTSUPPORTED; }
};

// D163: Data's formats, for OleSetClipboard: CF_TEXT alone.
struct Formats : IEnumFORMATETC {
    LONG refs = 1;
    int at = 0;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IEnumFORMATETC) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override {
        LONG left = --refs;
        if (left == 0) delete this;
        return left;
    }
    HRESULT STDMETHODCALLTYPE Next(ULONG count, FORMATETC *formats, ULONG *fetched) override {
        ULONG n = 0;
        if (count > 0 && at == 0) {
            formats[0] = {CF_TEXT, nullptr, DVASPECT_CONTENT, -1, TYMED_HGLOBAL};
            at = 1;
            n = 1;
        }
        if (fetched) *fetched = n;
        return n == count ? S_OK : S_FALSE;
    }
    HRESULT STDMETHODCALLTYPE Skip(ULONG count) override { at += count; return at <= 1 ? S_OK : S_FALSE; }
    HRESULT STDMETHODCALLTYPE Reset() override { at = 0; return S_OK; }
    HRESULT STDMETHODCALLTYPE Clone(IEnumFORMATETC **out) override {
        Formats *copy = new Formats;
        copy->at = at;
        *out = copy;
        return S_OK;
    }
};

HRESULT STDMETHODCALLTYPE Data::EnumFormatEtc(DWORD direction, IEnumFORMATETC **out) {
    if (direction != DATADIR_GET) return E_NOTIMPL;
    *out = new Formats;
    return S_OK;
}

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
    case WM_RBUTTONDOWN:
        // D163: the drag image helper's image, shown since start-up, taken away
        if (shown_helper) {
            say("HELPER-LEAVE %lx\n", (unsigned long)shown_helper->DragLeave());
            shown_helper->Release();
            shown_helper = nullptr;
        }
        return 0;
    case WM_DESTROY: {
        wchar_t text[32] = {};
        GetWindowTextW(kiwi, text, 32);
        say("EDIT-END [%ls]\n", text);
        say("GROUP-END %d %d\n", (int)SendMessageW(grouped, LVM_GETGROUPSTATE, 1, LVGS_COLLAPSED | LVGS_COLLAPSIBLE),
            (int)SendMessageW(grouped, LVM_GETGROUPSTATE, 2, LVGS_COLLAPSED | LVGS_COLLAPSIBLE));
    }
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

// ---- D163: the clipboard

// The clipboard's text in FORMAT (CF_TEXT or CF_UNICODETEXT), as narrow text, into OUT; the clipboard open.
static const char *clip_text(UINT format, char *out, int size) {
    HANDLE handle = GetClipboardData(format);
    out[0] = 0;
    if (!handle) return "(none)";
    void *p = GlobalLock(handle);
    if (format == CF_UNICODETEXT) WideCharToMultiByte(CP_ACP, 0, (wchar_t *)p, -1, out, size, nullptr, nullptr);
    else strncpy_s(out, size, (char *)p, _TRUNCATE);
    GlobalUnlock(handle);
    return out;
}

static HGLOBAL global_text(const wchar_t *text) {
    size_t bytes = (wcslen(text) + 1) * sizeof(wchar_t);
    HGLOBAL memory = GlobalAlloc(GMEM_MOVEABLE, bytes);
    memcpy(GlobalLock(memory), text, bytes);
    GlobalUnlock(memory);
    return memory;
}

static void clipboard_tests() {
    char a[64], b[64];
    // text: CF_UNICODETEXT set, CF_TEXT and the rest made from it
    DWORD sequence = GetClipboardSequenceNumber();
    BOOL opened = OpenClipboard(main_window);
    BOOL emptied = EmptyClipboard();
    HANDLE set = SetClipboardData(CF_UNICODETEXT, global_text(L"Pear"));
    say("CLIP-SET %d %d %d %d %d\n", opened, emptied, (int)(set != nullptr), (int)(GetClipboardOwner() == main_window),
        (int)(GetOpenClipboardWindow() == main_window));
    CloseClipboard();
    say("CLIP-CLOSED %d %d %lu %d\n", (int)(GetClipboardData(CF_TEXT) == nullptr), (int)(GetLastError() == ERROR_CLIPBOARD_NOT_OPEN),
        GetClipboardSequenceNumber() - sequence > 0 ? 1ul : 0ul, (int)(GetOpenClipboardWindow() == nullptr));
    OpenClipboard(main_window);
    say("CLIP-TEXT %s %s %d %d %d\n", clip_text(CF_TEXT, a, sizeof a), clip_text(CF_UNICODETEXT, b, sizeof b),
        IsClipboardFormatAvailable(CF_TEXT), IsClipboardFormatAvailable(CF_OEMTEXT), IsClipboardFormatAvailable(CF_BITMAP));
    say("CLIP-FORMATS %d", CountClipboardFormats());
    for (UINT f = EnumClipboardFormats(0); f; f = EnumClipboardFormats(f)) say(" %u", f);
    say("\n");
    CloseClipboard();
    // a registered format
    UINT mine = RegisterClipboardFormatW(L"DjosShellFormat");
    UINT again = RegisterClipboardFormatA("djosshellformat");
    wchar_t name[64] = {};
    int length = GetClipboardFormatNameW(mine, name, 64);
    OpenClipboard(main_window);
    EmptyClipboard();
    HGLOBAL bytes = GlobalAlloc(GMEM_MOVEABLE, 3);
    memcpy(GlobalLock(bytes), "xyz", 3);
    GlobalUnlock(bytes);
    SetClipboardData(mine, bytes);
    CloseClipboard();
    OpenClipboard(nullptr);
    HANDLE got = GetClipboardData(mine);
    char *p = got ? (char *)GlobalLock(got) : nullptr;
    say("CLIP-REGISTERED %d %d %d %ls %c%c%c %d %d\n", (int)(mine >= 0xC000), (int)(again == mine), length, name,
        p ? p[0] : '-', p ? p[1] : '-', p ? p[2] : '-', IsClipboardFormatAvailable(CF_TEXT), CountClipboardFormats());
    if (got) GlobalUnlock(got);
    CloseClipboard();
    // an EDIT control's cut, copy and paste
    HWND edit = CreateWindowW(L"EDIT", L"Plum", WS_CHILD | WS_BORDER, 20, 160, 120, 24, main_window, nullptr, instance, nullptr);
    SendMessageW(edit, EM_SETSEL, 0, -1);
    SendMessageW(edit, WM_CUT, 0, 0);
    wchar_t text[32] = {};
    GetWindowTextW(edit, text, 32);
    OpenClipboard(main_window);
    say("EDIT-CUT [%ls] %s\n", text, clip_text(CF_TEXT, a, sizeof a));
    CloseClipboard();
    SendMessageW(edit, WM_PASTE, 0, 0);
    SendMessageW(edit, WM_PASTE, 0, 0);
    GetWindowTextW(edit, text, 32);
    say("EDIT-PASTE [%ls]\n", text);
    OpenClipboard(main_window);
    EmptyClipboard();
    // a single-line field takes the first line.  (Windows sometimes prints [] here: its paste could not open the
    // clipboard, which another program, a clipboard history, had open just then.)
    SetClipboardData(CF_UNICODETEXT, global_text(L"Fig\r\nDate"));
    CloseClipboard();
    SendMessageW(edit, EM_SETSEL, 0, -1);
    SendMessageW(edit, WM_PASTE, 0, 0);
    GetWindowTextW(edit, text, 32);
    say("EDIT-PASTE-LINE [%ls]\n", text);
    SendMessageW(edit, EM_SETSEL, 0, -1);
    SendMessageW(edit, WM_CLEAR, 0, 0);
    GetWindowTextW(edit, text, 32);
    say("EDIT-CLEAR [%ls]\n", text);
    DestroyWindow(edit);

    // OLE's clipboard: Data put on it, read back three ways, then flushed
    HRESULT put = OleSetClipboard(&data);
    HRESULT current = OleIsCurrentClipboard(&data);
    OpenClipboard(main_window);
    say("OLE-CLIP %lx %lx %s %d\n", (unsigned long)put, (unsigned long)current, clip_text(CF_TEXT, a, sizeof a),
        IsClipboardFormatAvailable(CF_UNICODETEXT));
    CloseClipboard();
    IDataObject *object = nullptr;
    HRESULT gotten = OleGetClipboard(&object);
    FORMATETC text_format = {CF_TEXT, nullptr, DVASPECT_CONTENT, -1, TYMED_HGLOBAL};
    STGMEDIUM medium = {};
    HRESULT read = object ? object->GetData(&text_format, &medium) : E_FAIL;
    char *q = read == S_OK ? (char *)GlobalLock(medium.hGlobal) : nullptr;
    say("OLE-GET %lx %lx %s %lx\n", (unsigned long)gotten, (unsigned long)read, q ? q : "-",
        object ? (unsigned long)object->QueryGetData(&text_format) : 0ul);
    if (q) GlobalUnlock(medium.hGlobal);
    if (read == S_OK) ReleaseStgMedium(&medium);
    if (object) {
        IEnumFORMATETC *formats = nullptr;
        bool text_seen = false;
        if (object->EnumFormatEtc(DATADIR_GET, &formats) == S_OK) {
            FORMATETC f;
            ULONG n;
            while (formats->Next(1, &f, &n) == S_OK) if (f.cfFormat == CF_TEXT) text_seen = true;
            formats->Release();
        }
        say("OLE-ENUM %d\n", (int)text_seen);
        object->Release();
    }
    HRESULT flushed = OleFlushClipboard();
    OpenClipboard(main_window);
    say("OLE-FLUSH %lx %lx %s %ld\n", (unsigned long)flushed, (unsigned long)OleIsCurrentClipboard(&data),
        clip_text(CF_TEXT, a, sizeof a), data.refs);
    CloseClipboard();
}

// ---- D163: the Shell's drag image helper

static void helper_tests() {
    static const GUID nothing = {0x12345678, 0x1234, 0x1234, {1, 2, 3, 4, 5, 6, 7, 8}};
    IUnknown *none = nullptr;
    HRESULT absent = CoCreateInstance(nothing, nullptr, CLSCTX_INPROC_SERVER, IID_IUnknown, (void **)&none);
    IDragSourceHelper *source_helper = nullptr;
    HRESULT made = CoCreateInstance(CLSID_DragDropHelper, nullptr, CLSCTX_INPROC_SERVER, IID_IDragSourceHelper,
                                    (void **)&source_helper);
    IDropTargetHelper *target_helper = nullptr;
    HRESULT asked = source_helper ? source_helper->QueryInterface(IID_IDropTargetHelper, (void **)&target_helper) : E_FAIL;
    say("HELPER %lx %lx %lx %d\n", (unsigned long)absent, (unsigned long)made, (unsigned long)asked, (int)(none == nullptr));
    if (!source_helper || !target_helper) return;
    DWORD *bits = new DWORD[24 * 24];
    for (int k = 0; k < 24 * 24; k++) bits[k] = (k % 24) < 12 ? 0xFFFF8000 : 0xFF00FF00;   // orange, then green (keyed out)
    SHDRAGIMAGE image = {};
    image.sizeDragImage = {24, 24};
    image.ptOffset = {12, 12};
    image.hbmpDragImage = CreateBitmap(24, 24, 1, 32, bits);
    image.crColorKey = RGB(0, 255, 0);
    delete[] bits;
    HRESULT from_bitmap = source_helper->InitializeFromBitmap(&image, &data);
    POINT at = {200, 200};
    HRESULT entered = target_helper->DragEnter(main_window, &data, &at, DROPEFFECT_COPY);
    at.x = 220;
    HRESULT over = target_helper->DragOver(&at, DROPEFFECT_COPY);
    HRESULT hidden = target_helper->Show(FALSE);
    HRESULT shown = target_helper->Show(TRUE);
    say("HELPER-DRAG %lx %lx %lx %lx %lx\n", (unsigned long)from_bitmap, (unsigned long)entered, (unsigned long)over,
        (unsigned long)hidden, (unsigned long)shown);
    shown_helper = target_helper;                 // shown until a right click (DragLeave)
    source_helper->Release();
}

// ---- D163: collapsible groups

static int group_state(int id) { return (int)SendMessageW(grouped, LVM_GETGROUPSTATE, id, LVGS_COLLAPSED | LVGS_COLLAPSIBLE | LVGS_HIDDEN); }

static void set_group_state(int id, UINT state, UINT mask) {
    LVGROUP group = {};
    group.cbSize = sizeof group;
    group.mask = LVGF_STATE;
    group.state = state;
    group.stateMask = mask;
    SendMessageW(grouped, LVM_SETGROUPINFO, id, (LPARAM)&group);
}

static void group_tests() {
    RECT far0 = item_rect(grouped, 1);
    set_group_state(1, LVGS_COLLAPSIBLE, LVGS_COLLAPSIBLE);
    set_group_state(2, LVGS_COLLAPSIBLE, LVGS_COLLAPSIBLE);
    int collapsible = group_state(1);
    set_group_state(1, LVGS_COLLAPSED, LVGS_COLLAPSED);
    int collapsed = group_state(1);
    RECT far1 = item_rect(grouped, 1);
    LVGROUP info = {};
    info.cbSize = sizeof info;
    info.mask = LVGF_STATE;
    info.stateMask = LVGS_COLLAPSED | LVGS_COLLAPSIBLE;
    SendMessageW(grouped, LVM_GETGROUPINFO, 1, (LPARAM)&info);
    say("GROUP-COLLAPSE %d %d %d %u\n", collapsible, collapsed, (int)(far1.top < far0.top), info.state);
    set_group_state(1, 0, LVGS_COLLAPSED);
    RECT far2 = item_rect(grouped, 1);
    say("GROUP-EXPAND %d %d\n", group_state(1), (int)(far2.top == far0.top));
    LVGROUPMETRICS metrics = {};
    metrics.cbSize = sizeof metrics;
    metrics.mask = LVGMF_BORDERSIZE;
    metrics.Left = 3;
    metrics.Top = 4;
    SendMessageW(grouped, LVM_SETGROUPMETRICS, 0, (LPARAM)&metrics);
    LVGROUPMETRICS back = {};
    back.cbSize = sizeof back;
    back.mask = LVGMF_BORDERSIZE;
    SendMessageW(grouped, LVM_GETGROUPMETRICS, 0, (LPARAM)&back);
    say("GROUP-METRICS %u %u\n", back.Left, back.Top);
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

    clipboard_tests();
    kiwi = CreateWindowW(L"EDIT", L"Kiwi", WS_CHILD | WS_VISIBLE | WS_BORDER | ES_AUTOHSCROLL, 20, 160, 120, 24, main_window,
                         (HMENU)ID_KIWI, instance, nullptr);
    helper_tests();
    group_tests();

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
