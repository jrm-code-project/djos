// Two programs and the clipboard and OLE between them (DJOS D164): run as "clip target" and then "clip source".
// The target owns the clipboard first and is a clipboard viewer and a drop target with the Shell's drop target
// helper.  The source empties the clipboard (the target hears WM_DESTROYCLIPBOARD), sets text and a registered
// format for delayed rendering and joins the viewer chain in front of the target: its WM_DRAWCLIPBOARD passes on to
// the target, which pastes, so the source renders the text (WM_RENDERFORMAT) while the target waits.  A press in the
// source drags an IDataObject with text in an HGLOBAL, a registered format in a stream (CreateStreamOnHGlobal,
// TYMED_ISTREAM) and a drag image (IDragSourceHelper) onto the target, which reads both formats in Drop.  C in the
// target takes it out of the viewer chain (the source, first, hears WM_CHANGECBCHAIN); Q in the source destroys its
// window, which renders the registered format then (WM_RENDERALLFORMATS); Q in the target ends it.  DJOS's CLC-QEMU
// test win32-clipboard (clc/clc-programs-win32.lisp) drives both through programs/win32-clipboard-test.lisp; the
// lines are those Windows printed, driven by clipdrive.cpp.  build.bat makes clip.exe.
#include <windows.h>
#include <ole2.h>
#include <shlobj.h>
#include <stdio.h>
#include <string.h>

static HWND window, next_viewer;
static bool source_role, pasted, text_rendered, fruit_rendered;
static UINT fruit, stream_format;
static IDropTargetHelper *drop_helper;

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

static HGLOBAL global_text(const wchar_t *text) {
    size_t size = (wcslen(text) + 1) * sizeof(wchar_t);
    HGLOBAL memory = GlobalAlloc(GMEM_MOVEABLE, size);
    memcpy(GlobalLock(memory), text, size);
    GlobalUnlock(memory);
    return memory;
}

// ---- the target's drop target

struct Target : IDropTarget {
    LONG refs = 1;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IDropTarget) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    HRESULT STDMETHODCALLTYPE DragEnter(IDataObject *data, DWORD, POINTL point, DWORD *effect) override {
        POINT p = {point.x, point.y};
        if (drop_helper) drop_helper->DragEnter(window, data, &p, DROPEFFECT_COPY);
        int formats = 0;
        IEnumFORMATETC *each;
        if (data->EnumFormatEtc(DATADIR_GET, &each) == S_OK) {
            FORMATETC f;
            while (each->Next(1, &f, nullptr) == S_OK) formats++;
            each->Release();
        }
        FORMATETC bitmap = {CF_BITMAP, nullptr, DVASPECT_CONTENT, -1, TYMED_GDI};
        say("T-DRAGENTER formats %d bitmap %d\n", formats, data->QueryGetData(&bitmap) == S_OK);
        *effect = DROPEFFECT_COPY;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE DragOver(DWORD, POINTL point, DWORD *effect) override {
        POINT p = {point.x, point.y};
        if (drop_helper) drop_helper->DragOver(&p, DROPEFFECT_COPY);
        *effect = DROPEFFECT_COPY;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE DragLeave() override {
        if (drop_helper) drop_helper->DragLeave();
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE Drop(IDataObject *data, DWORD, POINTL point, DWORD *effect) override {
        POINT p = {point.x, point.y};
        if (drop_helper) drop_helper->Drop(data, &p, DROPEFFECT_COPY);
        FORMATETC text = {CF_UNICODETEXT, nullptr, DVASPECT_CONTENT, -1, TYMED_HGLOBAL};
        STGMEDIUM medium;
        if (data->GetData(&text, &medium) == S_OK) {
            say("T-DROP %ls tymed %d\n", (const wchar_t *)GlobalLock(medium.hGlobal), (int)medium.tymed);
            GlobalUnlock(medium.hGlobal);
            ReleaseStgMedium(&medium);
        }
        FORMATETC stream = {(CLIPFORMAT)stream_format, nullptr, DVASPECT_CONTENT, -1, TYMED_ISTREAM};
        if (data->GetData(&stream, &medium) == S_OK) {
            char bytes[64] = {};
            ULONG got = 0;
            LARGE_INTEGER start = {};
            medium.pstm->Seek(start, STREAM_SEEK_SET, nullptr);
            medium.pstm->Read(bytes, sizeof bytes - 1, &got);
            STATSTG stat;
            medium.pstm->Stat(&stat, STATFLAG_NONAME);
            say("T-STREAM %s tymed %d size %d\n", bytes, (int)medium.tymed, (int)stat.cbSize.QuadPart);
            ReleaseStgMedium(&medium);
        }
        *effect = DROPEFFECT_COPY;
        return S_OK;
    }
};

static Target target;

// ---- the source's data object and drop source

struct Formats : IEnumFORMATETC {
    LONG refs = 1;
    int at = 0;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IEnumFORMATETC) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { LONG n = --refs; if (n == 0) delete this; return n; }
    HRESULT STDMETHODCALLTYPE Next(ULONG count, FORMATETC *out, ULONG *fetched) override {
        ULONG n = 0;
        while (n < count && at < 2) {
            FORMATETC f = {at == 0 ? (CLIPFORMAT)CF_UNICODETEXT : (CLIPFORMAT)stream_format, nullptr, DVASPECT_CONTENT, -1,
                           at == 0 ? (DWORD)TYMED_HGLOBAL : (DWORD)TYMED_ISTREAM};
            out[n++] = f;
            at++;
        }
        if (fetched) *fetched = n;
        return n == count ? S_OK : S_FALSE;
    }
    HRESULT STDMETHODCALLTYPE Skip(ULONG count) override { at += count; return at <= 2 ? S_OK : S_FALSE; }
    HRESULT STDMETHODCALLTYPE Reset() override { at = 0; return S_OK; }
    HRESULT STDMETHODCALLTYPE Clone(IEnumFORMATETC **out) override {
        Formats *copy = new Formats;
        copy->at = at;
        *out = copy;
        return S_OK;
    }
};

struct Data : IDataObject {
    LONG refs = 1;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IDataObject) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    HRESULT STDMETHODCALLTYPE GetData(FORMATETC *f, STGMEDIUM *medium) override {
        if (f->cfFormat == CF_UNICODETEXT && (f->tymed & TYMED_HGLOBAL)) {
            medium->tymed = TYMED_HGLOBAL;
            medium->hGlobal = global_text(L"Papaya");
            medium->pUnkForRelease = nullptr;
            return S_OK;
        }
        if (f->cfFormat == stream_format && (f->tymed & TYMED_ISTREAM)) {
            static const char bytes[] = "Kiwi stream";
            IStream *stream;
            CreateStreamOnHGlobal(nullptr, TRUE, &stream);
            stream->Write(bytes, sizeof bytes, nullptr);
            LARGE_INTEGER start = {};
            stream->Seek(start, STREAM_SEEK_SET, nullptr);
            medium->tymed = TYMED_ISTREAM;
            medium->pstm = stream;
            medium->pUnkForRelease = nullptr;
            return S_OK;
        }
        return DV_E_FORMATETC;
    }
    HRESULT STDMETHODCALLTYPE GetDataHere(FORMATETC *, STGMEDIUM *) override { return E_NOTIMPL; }
    HRESULT STDMETHODCALLTYPE QueryGetData(FORMATETC *f) override {
        return f->cfFormat == CF_UNICODETEXT || f->cfFormat == stream_format ? S_OK : DV_E_FORMATETC;
    }
    HRESULT STDMETHODCALLTYPE GetCanonicalFormatEtc(FORMATETC *, FORMATETC *out) override {
        out->ptd = nullptr;
        return E_NOTIMPL;
    }
    // the Shell's helper keeps its drag image in the data object
    HRESULT STDMETHODCALLTYPE SetData(FORMATETC *, STGMEDIUM *medium, BOOL release) override {
        if (release) ReleaseStgMedium(medium);
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE EnumFormatEtc(DWORD direction, IEnumFORMATETC **out) override {
        if (direction != DATADIR_GET) return E_NOTIMPL;
        *out = new Formats;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE DAdvise(FORMATETC *, DWORD, IAdviseSink *, DWORD *) override { return OLE_E_ADVISENOTSUPPORTED; }
    HRESULT STDMETHODCALLTYPE DUnadvise(DWORD) override { return OLE_E_ADVISENOTSUPPORTED; }
    HRESULT STDMETHODCALLTYPE EnumDAdvise(IEnumSTATDATA **) override { return OLE_E_ADVISENOTSUPPORTED; }
};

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
        if (escape) return DRAGDROP_S_CANCEL;
        return keys & MK_LBUTTON ? S_OK : DRAGDROP_S_DROP;
    }
    HRESULT STDMETHODCALLTYPE GiveFeedback(DWORD) override { return DRAGDROP_S_USEDEFAULTCURSORS; }
};

static void drag() {
    Data data;
    Source source;
    // the drag image: 24 by 16, blue
    IDragSourceHelper *helper;
    if (CoCreateInstance(CLSID_DragDropHelper, nullptr, CLSCTX_INPROC_SERVER, IID_IDragSourceHelper, (void **)&helper) == S_OK) {
        HDC screen = GetDC(nullptr);
        HDC dc = CreateCompatibleDC(screen);
        HBITMAP bitmap = CreateCompatibleBitmap(screen, 24, 16);
        HGDIOBJ before = SelectObject(dc, bitmap);
        RECT all = {0, 0, 24, 16};
        HBRUSH blue = CreateSolidBrush(RGB(0, 0, 255));
        FillRect(dc, &all, blue);
        DeleteObject(blue);
        SelectObject(dc, before);
        DeleteDC(dc);
        ReleaseDC(nullptr, screen);
        SHDRAGIMAGE image = {{24, 16}, {12, 8}, bitmap, CLR_NONE};
        if (helper->InitializeFromBitmap(&image, &data) != S_OK) DeleteObject(bitmap);
        helper->Release();
    }
    DWORD effect = 0;
    HRESULT result = DoDragDrop(&data, &source, DROPEFFECT_COPY, &effect);
    say("S-DRAGDROP %s effect %d\n", result == DRAGDROP_S_DROP ? "drop" : "other", (int)effect);
}

// ---- both

static void render(UINT format) {
    if (format == CF_UNICODETEXT) {
        say("S-RENDER text\n");
        SetClipboardData(CF_UNICODETEXT, global_text(L"Mango"));
        text_rendered = true;
    } else if (format == fruit) {
        say("S-RENDER fruit\n");
        SetClipboardData(fruit, global_text(L"Guava"));
        fruit_rendered = true;
    }
}

static LRESULT CALLBACK procedure(HWND hwnd, UINT message, WPARAM wparam, LPARAM lparam) {
    const char *me = source_role ? "S" : "T";
    switch (message) {
    case WM_DRAWCLIPBOARD:
        if (!source_role && !pasted && GetClipboardOwner() && GetClipboardOwner() != hwnd && IsClipboardFormatAvailable(fruit)) {
            pasted = true;
            if (OpenClipboard(hwnd)) {
                HANDLE text = GetClipboardData(CF_UNICODETEXT);
                say("T-PASTE %ls fruit %d\n", text ? (const wchar_t *)GlobalLock(text) : L"(none)", IsClipboardFormatAvailable(fruit));
                if (text) GlobalUnlock(text);
                CloseClipboard();
            }
        }
        if (next_viewer) SendMessageW(next_viewer, message, wparam, lparam);
        return 0;
    case WM_CHANGECBCHAIN:
        say("%s-CHANGECBCHAIN removes-next %d\n", me, (HWND)wparam == next_viewer);
        if ((HWND)wparam == next_viewer) next_viewer = (HWND)lparam;
        else if (next_viewer) SendMessageW(next_viewer, message, wparam, lparam);
        return 0;
    case WM_DESTROYCLIPBOARD:
        say("%s-DESTROYCLIPBOARD\n", me);
        return 0;
    case WM_RENDERFORMAT:
        render((UINT)wparam);
        return 0;
    case WM_RENDERALLFORMATS:
        say("S-RENDERALL\n");
        if (OpenClipboard(hwnd)) {
            if (GetClipboardOwner() == hwnd) {
                if (!text_rendered) render(CF_UNICODETEXT);
                if (!fruit_rendered) render(fruit);
            }
            CloseClipboard();
        }
        return 0;
    case WM_LBUTTONDOWN:
        if (source_role) drag();
        return 0;
    case WM_KEYDOWN:
        if (wparam == 'C' && !source_role) {
            BOOL changed = ChangeClipboardChain(hwnd, next_viewer);
            say("T-CHANGED %d\n", changed);
        } else if (wparam == 'Q') {
            DestroyWindow(hwnd);
        }
        return 0;
    case WM_DESTROY:
        if (source_role) ChangeClipboardChain(hwnd, next_viewer);
        else RevokeDragDrop(hwnd);
        PostQuitMessage(0);
        return 0;
    }
    return DefWindowProcW(hwnd, message, wparam, lparam);
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE, PWSTR arguments, int) {
    source_role = wcsstr(arguments, L"source") != nullptr;
    OleInitialize(nullptr);
    fruit = RegisterClipboardFormatW(L"DJOS Fruit");
    stream_format = RegisterClipboardFormatW(L"DJOS Stream");
    WNDCLASSW c = {};
    c.lpfnWndProc = procedure;
    c.hInstance = instance;
    c.hCursor = LoadCursor(nullptr, IDC_ARROW);
    c.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    c.lpszClassName = source_role ? L"ClipSource" : L"ClipTarget";
    RegisterClassW(&c);
    window = CreateWindowExW(0, c.lpszClassName, source_role ? L"Clip Source" : L"Clip Target", WS_OVERLAPPEDWINDOW | WS_VISIBLE,
                             source_role ? 40 : 400, 60, 300, 200, nullptr, nullptr, instance, nullptr);
    if (source_role) {
        next_viewer = SetClipboardViewer(window);
        say("S-VIEWER next %d first %d\n", next_viewer != nullptr, GetClipboardViewer() == window);
        if (OpenClipboard(window)) {
            EmptyClipboard();
            SetClipboardData(CF_UNICODETEXT, nullptr);
            SetClipboardData(fruit, nullptr);
            say("S-DELAYED owner %d text %d fruit %d\n", GetClipboardOwner() == window, IsClipboardFormatAvailable(CF_UNICODETEXT),
                IsClipboardFormatAvailable(fruit));
            CloseClipboard();
        }
    } else {
        if (OpenClipboard(window)) {
            EmptyClipboard();
            SetClipboardData(CF_UNICODETEXT, global_text(L"Lime"));
            CloseClipboard();
        }
        next_viewer = SetClipboardViewer(window);
        say("T-VIEWER first %d\n", GetClipboardViewer() == window);
        CoCreateInstance(CLSID_DragDropHelper, nullptr, CLSCTX_INPROC_SERVER, IID_IDropTargetHelper, (void **)&drop_helper);
        say("T-REGISTER %d\n", RegisterDragDrop(window, &target) == S_OK);
    }
    MSG m;
    while (GetMessageW(&m, nullptr, 0, 0) > 0) {
        TranslateMessage(&m);
        DispatchMessageW(&m);
    }
    if (drop_helper) drop_helper->Release();
    say("%s-END\n", source_role ? "S" : "T");
    OleUninitialize();
    return 0;
}
