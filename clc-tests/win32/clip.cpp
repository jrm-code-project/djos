// Two programs and the clipboard and OLE between them (DJOS D164, D165): run as "clip target" and then "clip source".
// The target puts its IDataObject on OLE's clipboard, and is a clipboard viewer and a drop target with the Shell's
// drop target helper.  The source first reads OLE's clipboard (D165: a storage, a bitmap and a file, each in the
// medium it comes in), empties the clipboard, sets text and a registered format for delayed rendering and joins the
// viewer chain in front of the target: its WM_DRAWCLIPBOARD passes on to the target, which pastes, so the source
// renders the text (WM_RENDERFORMAT) while the target waits.  A press in the source drags the same IDataObject (text
// in an HGLOBAL, a registered format in a stream from CreateStreamOnHGlobal, D165's storage on an ILockBytes, bitmap
// and file) with a drag image (IDragSourceHelper) onto the target, which reads every format in Drop.  C in the
// target takes it out of the viewer chain (the source, first, hears WM_CHANGECBCHAIN); Q in the source destroys its
// window, which renders the registered format then (WM_RENDERALLFORMATS); Q in the target ends it.  DJOS's CLC-QEMU
// test win32-clipboard (clc/clc-programs-win32-ole.lisp) drives both through programs/win32-clipboard-test.lisp; the
// lines are those Windows printed, driven by clipdrive.cpp.  build.bat makes clip.exe.
#include <windows.h>
#include <ole2.h>
#include <shlobj.h>
#include <stdio.h>
#include <string.h>

static HWND window, next_viewer;
static bool source_role, pasted, text_rendered, fruit_rendered;
static UINT fruit, stream_format, storage_format, file_format;
static FORMATETC offered[5];
static const CLSID kiwi_class = {0x12345678, 0x9ABC, 0xDEF0, {1, 2, 3, 4, 5, 6, 7, 8}};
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

// D165: what came in a storage, a bitmap or a file, printed with TAG

static void write_stream(IStorage *storage, const wchar_t *name, const char *bytes) {
    IStream *stream;
    if (storage->CreateStream(name, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &stream) == S_OK) {
        stream->Write(bytes, (ULONG)strlen(bytes) + 1, nullptr);
        stream->Release();
    }
}

static void read_stream(IStorage *storage, const wchar_t *name, char *out, int size) {
    IStream *stream;
    out[0] = 0;
    if (storage->OpenStream(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream) == S_OK) {
        ULONG got = 0;
        stream->Read(out, size - 1, &got);
        out[got] = 0;
        stream->Release();
    } else {
        strcpy(out, "(none)");
    }
}

static void show_storage(IStorage *storage, const char *tag) {
    STATSTG stat;
    storage->Stat(&stat, STATFLAG_NONAME);
    char elements[256] = "";
    IEnumSTATSTG *each;
    if (storage->EnumElements(0, nullptr, 0, &each) == S_OK) {
        STATSTG e;
        while (each->Next(1, &e, nullptr) == S_OK) {
            char one[64];
            snprintf(one, sizeof one, " %ls:%d:%d", e.pwcsName, (int)e.type, (int)e.cbSize.QuadPart);
            strcat(elements, one);
            CoTaskMemFree(e.pwcsName);
        }
        each->Release();
    }
    char kiwi[32], pulp[32] = "(none)";
    read_stream(storage, L"kiwi", kiwi, sizeof kiwi);
    IStorage *inner;
    if (storage->OpenStorage(L"Inner", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &inner) == S_OK) {
        read_stream(inner, L"Pulp", pulp, sizeof pulp);
        inner->Release();
    }
    IStream *again = nullptr;
    HRESULT exists = storage->CreateStream(L"KIWI", STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &again);
    if (again) again->Release();
    say("%s-STORAGE type %d class %d bits %x%s kiwi %s pulp %s again %08x\n", tag, (int)stat.type,
        IsEqualCLSID(stat.clsid, kiwi_class), (unsigned)stat.grfStateBits, elements, kiwi, pulp, (unsigned)exists);
}

static void show_file(const wchar_t *name, const char *tag) {
    char bytes[32] = "";
    HANDLE file = CreateFileW(name, GENERIC_READ, FILE_SHARE_READ, nullptr, OPEN_EXISTING, 0, nullptr);
    if (file != INVALID_HANDLE_VALUE) {
        DWORD got = 0;
        ReadFile(file, bytes, sizeof bytes - 1, &got, nullptr);
        bytes[got] = 0;
        CloseHandle(file);
    }
    const wchar_t *base = wcsrchr(name, L'\\');
    say("%s-FILE %ls %s\n", tag, base ? base + 1 : name, bytes);
}

static void show_bitmap(HBITMAP bitmap, const char *tag) {
    BITMAP b = {};
    GetObjectW(bitmap, sizeof b, &b);
    HDC dc = CreateCompatibleDC(nullptr);
    HGDIOBJ before = SelectObject(dc, bitmap);
    COLORREF corner = GetPixel(dc, 0, 0), dot = GetPixel(dc, 1, 1);
    SelectObject(dc, before);
    DeleteDC(dc);
    say("%s-BITMAP %d %d %06x %06x\n", tag, (int)b.bmWidth, (int)b.bmHeight, (unsigned)corner, (unsigned)dot);
}

// every medium of DATA (a data object of the other program's, through OLE) shown with TAG
static void show_media(IDataObject *data, const char *tag) {
    STGMEDIUM medium;
    FORMATETC storage = {(CLIPFORMAT)storage_format, nullptr, DVASPECT_CONTENT, -1, TYMED_ISTORAGE};
    if (data->GetData(&storage, &medium) == S_OK) {
        show_storage(medium.pstg, tag);
        ReleaseStgMedium(&medium);
    } else {
        say("%s-STORAGE none\n", tag);
    }
    FORMATETC bitmap = {CF_BITMAP, nullptr, DVASPECT_CONTENT, -1, TYMED_GDI};
    if (data->GetData(&bitmap, &medium) == S_OK) {
        show_bitmap(medium.hBitmap, tag);
        ReleaseStgMedium(&medium);
    } else {
        say("%s-BITMAP none\n", tag);
    }
    FORMATETC file = {(CLIPFORMAT)file_format, nullptr, DVASPECT_CONTENT, -1, TYMED_FILE};
    HRESULT result = data->GetData(&file, &medium);
    if (result == S_OK) {
        wchar_t name[MAX_PATH];
        wcscpy(name, medium.lpszFileName);
        show_file(name, tag);
        ReleaseStgMedium(&medium);
        say("%s-FILE-GONE %d\n", tag, GetFileAttributesW(name) == INVALID_FILE_ATTRIBUTES);
    } else {
        say("%s-FILE none %08x\n", tag, (unsigned)result);
    }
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
        FORMATETC file = {(CLIPFORMAT)file_format, nullptr, DVASPECT_CONTENT, -1, TYMED_FILE};
        say("T-DRAGENTER formats %d bitmap %d file %d\n", formats, data->QueryGetData(&bitmap) == S_OK, data->QueryGetData(&file) == S_OK);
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
        show_media(data, "T");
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
        while (n < count && at < 5) out[n++] = offered[at++];
        if (fetched) *fetched = n;
        return n == count ? S_OK : S_FALSE;
    }
    HRESULT STDMETHODCALLTYPE Skip(ULONG count) override { at += count; return at <= 5 ? S_OK : S_FALSE; }
    HRESULT STDMETHODCALLTYPE Reset() override { at = 0; return S_OK; }
    HRESULT STDMETHODCALLTYPE Clone(IEnumFORMATETC **out) override {
        Formats *copy = new Formats;
        copy->at = at;
        *out = copy;
        return S_OK;
    }
};

// a file medium's pUnkForRelease: its last Release deletes the file.  Without one, COM's marshalling stub in the
// source releases the medium (deleting the file) as soon as it has sent it, and the target may find it gone first
struct FileKeeper : IUnknown {
    LONG refs = 1;
    wchar_t name[MAX_PATH];
    explicit FileKeeper(const wchar_t *file) { wcscpy(name, file); }
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override {
        LONG left = --refs;
        if (left == 0) { DeleteFileW(name); delete this; }
        return left;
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
        if (f->cfFormat == storage_format && (f->tymed & TYMED_ISTORAGE)) {
            ILockBytes *bytes;
            IStorage *storage;
            CreateILockBytesOnHGlobal(nullptr, TRUE, &bytes);
            HRESULT made = StgCreateDocfileOnILockBytes(bytes, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
            bytes->Release();
            if (made != S_OK) return made;
            storage->SetClass(kiwi_class);
            storage->SetStateBits(5, 0xF);
            write_stream(storage, L"Kiwi", "Seeds");
            IStorage *inner;
            if (storage->CreateStorage(L"Inner", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &inner) == S_OK) {
                write_stream(inner, L"Pulp", "Juice");
                inner->Release();
            }
            write_stream(storage, L"Ab", "x");
            storage->Commit(STGC_DEFAULT);
            medium->tymed = TYMED_ISTORAGE;
            medium->pstg = storage;
            medium->pUnkForRelease = nullptr;
            return S_OK;
        }
        if (f->cfFormat == CF_BITMAP && (f->tymed & TYMED_GDI)) {
            HDC screen = GetDC(nullptr);
            HDC dc = CreateCompatibleDC(screen);
            HBITMAP bitmap = CreateCompatibleBitmap(screen, 8, 4);
            HGDIOBJ before = SelectObject(dc, bitmap);
            RECT all = {0, 0, 8, 4};
            HBRUSH red = CreateSolidBrush(RGB(255, 0, 0));
            FillRect(dc, &all, red);
            DeleteObject(red);
            SetPixel(dc, 1, 1, RGB(0, 255, 0));
            SelectObject(dc, before);
            DeleteDC(dc);
            ReleaseDC(nullptr, screen);
            medium->tymed = TYMED_GDI;
            medium->hBitmap = bitmap;
            medium->pUnkForRelease = nullptr;
            return S_OK;
        }
        if (f->cfFormat == file_format && (f->tymed & TYMED_FILE)) {
            wchar_t name[MAX_PATH];
            GetFullPathNameW(L"clipfile.txt", MAX_PATH, name, nullptr);
            HANDLE file = CreateFileW(name, GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS, 0, nullptr);
            if (file == INVALID_HANDLE_VALUE) return STG_E_ACCESSDENIED;
            DWORD written;
            WriteFile(file, "Banana", 6, &written, nullptr);
            CloseHandle(file);
            size_t size = (wcslen(name) + 1) * sizeof(wchar_t);
            medium->tymed = TYMED_FILE;
            medium->lpszFileName = (LPOLESTR)CoTaskMemAlloc(size);
            memcpy(medium->lpszFileName, name, size);
            medium->pUnkForRelease = new FileKeeper(name);
            return S_OK;
        }
        return DV_E_FORMATETC;
    }
    HRESULT STDMETHODCALLTYPE GetDataHere(FORMATETC *, STGMEDIUM *) override { return E_NOTIMPL; }
    HRESULT STDMETHODCALLTYPE QueryGetData(FORMATETC *f) override {
        for (FORMATETC &o : offered)
            if (o.cfFormat == f->cfFormat) return S_OK;
        return DV_E_FORMATETC;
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

static Data shared_data;

static void drag() {
    Data &data = shared_data;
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
    storage_format = RegisterClipboardFormatW(L"DJOS Storage");
    file_format = RegisterClipboardFormatW(L"DJOS File");
    const UINT formats[5] = {CF_UNICODETEXT, stream_format, storage_format, CF_BITMAP, file_format};
    const DWORD media[5] = {TYMED_HGLOBAL, TYMED_ISTREAM, TYMED_ISTORAGE, TYMED_GDI, TYMED_FILE};
    for (int k = 0; k < 5; k++) offered[k] = {(CLIPFORMAT)formats[k], nullptr, DVASPECT_CONTENT, -1, media[k]};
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
        // D165: what the target put on OLE's clipboard
        IDataObject *clip;
        if (OleGetClipboard(&clip) == S_OK) {
            show_media(clip, "S");
            clip->Release();
        }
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
        say("T-OLESET %08x\n", (unsigned)OleSetClipboard(&shared_data));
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
