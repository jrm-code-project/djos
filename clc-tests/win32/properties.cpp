// OLE property sets (DJOS D167): IPropertySetStorage, IPropertyStorage and the property set stream.
// "properties make FILE" writes the fixture a run reads (made by Windows: clc-tests/win32/windows-props.stg, an ANSI
// set of code page 1252 among others); "properties show FILE" prints a compound file's property sets; "properties"
// runs the test: element names, a Unicode set and every type DJOS keeps written and dumped, an ANSI set, the rules
// of names and IDs, a case-sensitive set, a set without names, the sets of a storage, one opened to read, a
// non-simple set, the user-defined properties beside the document's, a set in a file, on a stream, through
// StgCreateStorageEx, PROPVARIANTs and BSTRs, then the fixture.  Bytes are dumped only of sets that never shrank
// while open (Windows then keeps the stream's old size).
#include <windows.h>
#include <ole2.h>
#include <propidl.h>
#include <stdio.h>
#include <string.h>

static const FMTID custom = {0x12345678, 0x9ABC, 0xDEF0, {0x01, 0x23, 0x45, 0x67, 0x89, 0xAB, 0xCD, 0xEF}};
static const FMTID other = {0x11111111, 0x2222, 0x3333, {4, 4, 4, 4, 4, 4, 4, 4}};
static const FMTID cased = {0x87654321, 0, 0, {1, 2, 3, 4, 5, 6, 7, 8}};
static const FMTID nonsimple = {0x99999999, 0, 0, {1, 1, 1, 1, 1, 1, 1, 1}};
static const CLSID test_class = {0xC1A55, 0x1, 0x2, {3, 4, 5, 6, 7, 8, 9, 10}};

static PROPSPEC id(PROPID p) { PROPSPEC s; s.ulKind = PRSPEC_PROPID; s.propid = p; return s; }
static PROPSPEC named(const wchar_t *n) { PROPSPEC s; s.ulKind = PRSPEC_LPWSTR; s.lpwstr = (LPOLESTR)n; return s; }

static IStorage *temporary() {
    IStorage *storage = nullptr;
    StgCreateDocfile(nullptr, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE | STGM_DELETEONRELEASE, 0, &storage);
    return storage;
}

static IPropertySetStorage *sets_of(IStorage *storage) {
    IPropertySetStorage *sets = nullptr;
    storage->QueryInterface(IID_IPropertySetStorage, (void **)&sets);
    return sets;
}

static void hex(const unsigned char *bytes, size_t count) {
    for (size_t k = 0; k < count; k++) printf("%s%02x", k % 32 ? "" : "\n ", bytes[k]);
}

// the bytes of the set FMTID's element (a non-simple set's CONTENTS)
static void dump(const char *label, IStorage *storage, const FMTID &fmtid) {
    wchar_t name[32];
    FmtIdToPropStgName(&fmtid, name);
    IStream *stream = nullptr;
    IStorage *inner = nullptr;                // released after its stream is read: Windows reverts what it opened
    HRESULT hr = storage->OpenStream(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream);
    if (FAILED(hr) && SUCCEEDED(storage->OpenStorage(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &inner)))
        hr = inner->OpenStream(L"CONTENTS", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream);
    printf("%s %08lx", label, hr);
    if (stream) {
        unsigned char bytes[4096];
        ULONG got = 0;
        stream->Read(bytes, sizeof bytes, &got);
        stream->Release();
        if (inner) inner->Release();
        printf(" %lu", got);
        hex(bytes, got);
    }
    printf("\n");
}

static void value(const PROPVARIANT &v);

// an IStorage of the program's own, handing every call to a DJOS (or Windows) storage
class Delegate : public IStorage {
public:
    IStorage *inner;
    LONG refs = 1;
    explicit Delegate(IStorage *storage) : inner(storage) {}
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IStorage) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    HRESULT STDMETHODCALLTYPE CreateStream(const OLECHAR *n, DWORD m, DWORD a, DWORD b, IStream **s) override { return inner->CreateStream(n, m, a, b, s); }
    HRESULT STDMETHODCALLTYPE OpenStream(const OLECHAR *n, void *r, DWORD m, DWORD a, IStream **s) override { return inner->OpenStream(n, r, m, a, s); }
    HRESULT STDMETHODCALLTYPE CreateStorage(const OLECHAR *n, DWORD m, DWORD a, DWORD b, IStorage **s) override { return inner->CreateStorage(n, m, a, b, s); }
    HRESULT STDMETHODCALLTYPE OpenStorage(const OLECHAR *n, IStorage *p, DWORD m, SNB x, DWORD r, IStorage **s) override { return inner->OpenStorage(n, p, m, x, r, s); }
    HRESULT STDMETHODCALLTYPE CopyTo(DWORD c, const IID *i, SNB x, IStorage *d) override { return inner->CopyTo(c, i, x, d); }
    HRESULT STDMETHODCALLTYPE MoveElementTo(const OLECHAR *n, IStorage *d, const OLECHAR *t, DWORD f) override { return inner->MoveElementTo(n, d, t, f); }
    HRESULT STDMETHODCALLTYPE Commit(DWORD f) override { return inner->Commit(f); }
    HRESULT STDMETHODCALLTYPE Revert() override { return inner->Revert(); }
    HRESULT STDMETHODCALLTYPE EnumElements(DWORD a, void *b, DWORD c, IEnumSTATSTG **e) override { return inner->EnumElements(a, b, c, e); }
    HRESULT STDMETHODCALLTYPE DestroyElement(const OLECHAR *n) override { return inner->DestroyElement(n); }
    HRESULT STDMETHODCALLTYPE RenameElement(const OLECHAR *a, const OLECHAR *b) override { return inner->RenameElement(a, b); }
    HRESULT STDMETHODCALLTYPE SetElementTimes(const OLECHAR *n, const FILETIME *a, const FILETIME *b, const FILETIME *c) override { return inner->SetElementTimes(n, a, b, c); }
    HRESULT STDMETHODCALLTYPE SetClass(REFCLSID c) override { return inner->SetClass(c); }
    HRESULT STDMETHODCALLTYPE SetStateBits(DWORD a, DWORD b) override { return inner->SetStateBits(a, b); }
    HRESULT STDMETHODCALLTYPE Stat(STATSTG *s, DWORD f) override { return inner->Stat(s, f); }
};

// an IStream of the program's own, over a byte array: DJOS reads and writes it through its methods
class Bytes : public IStream {
public:
    LONG refs = 1;
    unsigned char data[4096] = {};
    ULONG size = 0, position = 0;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_IStream || iid == IID_ISequentialStream) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    HRESULT STDMETHODCALLTYPE Read(void *to, ULONG count, ULONG *done) override {
        ULONG n = position >= size ? 0 : min(count, size - position);
        memcpy(to, data + position, n);
        position += n;
        if (done) *done = n;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE Write(const void *from, ULONG count, ULONG *done) override {
        if (position + count > sizeof data) return STG_E_MEDIUMFULL;
        memcpy(data + position, from, count);
        position += count;
        if (position > size) size = position;
        if (done) *done = count;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE Seek(LARGE_INTEGER move, DWORD origin, ULARGE_INTEGER *at) override {
        LONGLONG base = origin == STREAM_SEEK_SET ? 0 : origin == STREAM_SEEK_CUR ? position : size;
        position = (ULONG)(base + move.QuadPart);
        if (at) at->QuadPart = position;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE SetSize(ULARGE_INTEGER n) override {
        if (n.QuadPart > sizeof data) return STG_E_MEDIUMFULL;
        if (n.QuadPart > size) memset(data + size, 0, (size_t)(n.QuadPart - size));
        size = (ULONG)n.QuadPart;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE CopyTo(IStream *to, ULARGE_INTEGER count, ULARGE_INTEGER *read, ULARGE_INTEGER *written) override {
        ULONG n = position >= size ? 0 : (ULONG)min(count.QuadPart, (ULONGLONG)(size - position)), done = 0;
        HRESULT hr = to->Write(data + position, n, &done);
        position += n;
        if (read) read->QuadPart = n;
        if (written) written->QuadPart = done;
        return hr;
    }
    HRESULT STDMETHODCALLTYPE Commit(DWORD) override { return S_OK; }
    HRESULT STDMETHODCALLTYPE Revert() override { return S_OK; }
    HRESULT STDMETHODCALLTYPE LockRegion(ULARGE_INTEGER, ULARGE_INTEGER, DWORD) override { return STG_E_INVALIDFUNCTION; }
    HRESULT STDMETHODCALLTYPE UnlockRegion(ULARGE_INTEGER, ULARGE_INTEGER, DWORD) override { return STG_E_INVALIDFUNCTION; }
    HRESULT STDMETHODCALLTYPE Stat(STATSTG *stat, DWORD) override {
        memset(stat, 0, sizeof *stat);
        stat->type = STGTY_STREAM;
        stat->cbSize.QuadPart = size;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE Clone(IStream **out) override { *out = nullptr; return E_NOTIMPL; }
};

// a name, its characters past ASCII as \uXXXX
static void wname(const wchar_t *name) {
    if (!name) { printf("-"); return; }
    for (; *name; name++) if (*name < 128) printf("%c", (char)*name); else printf("\\u%04x", *name);
}

static void element(VARTYPE type, const void *at) {
    switch (type) {
    case VT_I1: printf("%d", *(const signed char *)at); break;
    case VT_UI1: printf("%u", *(const unsigned char *)at); break;
    case VT_I2: printf("%d", *(const short *)at); break;
    case VT_UI2: printf("%u", *(const unsigned short *)at); break;
    case VT_BOOL: printf("%d", *(const VARIANT_BOOL *)at); break;
    case VT_I4: case VT_INT: printf("%ld", *(const LONG *)at); break;
    case VT_UI4: case VT_UINT: printf("%lu", *(const ULONG *)at); break;
    case VT_ERROR: printf("%08lx", *(const ULONG *)at); break;
    case VT_R4: printf("%g", *(const float *)at); break;
    case VT_R8: case VT_DATE: printf("%g", *(const double *)at); break;
    case VT_I8: case VT_CY: printf("%lld", *(const LONGLONG *)at); break;
    case VT_UI8: printf("%llu", *(const ULONGLONG *)at); break;
    case VT_FILETIME: printf("%08lx%08lx", ((const FILETIME *)at)->dwHighDateTime, ((const FILETIME *)at)->dwLowDateTime); break;
    case VT_CLSID: printf("%08lx", ((const CLSID *)at)->Data1); break;
    case VT_LPSTR: printf("'%s'", *(char *const *)at); break;
    case VT_LPWSTR: printf("'%ls'", *(wchar_t *const *)at); break;
    case VT_BSTR: printf("'%ls'/%u", *(BSTR const *)at, SysStringLen(*(BSTR const *)at)); break;
    case VT_CF: {
        const CLIPDATA *clip = (const CLIPDATA *)at;
        printf("cf %lu %ld", clip->cbSize, clip->ulClipFmt);
        hex(clip->pClipData, clip->cbSize - 4);
        break;
    }
    case VT_VARIANT: value(*(const PROPVARIANT *)at); break;
    case VT_DECIMAL: printf("decimal %u", ((const DECIMAL *)at)->scale); break;
    default: printf("?");
    }
}

static size_t element_bytes(VARTYPE type) {
    switch (type) {
    case VT_I1: case VT_UI1: return 1;
    case VT_I2: case VT_UI2: case VT_BOOL: return 2;
    case VT_I4: case VT_UI4: case VT_R4: case VT_ERROR: return 4;
    case VT_CLSID: case VT_DECIMAL: return 16;
    case VT_CF: return sizeof(CLIPDATA);
    case VT_VARIANT: return sizeof(PROPVARIANT);
    case VT_LPSTR: case VT_LPWSTR: case VT_BSTR: return sizeof(void *);
    default: return 8;
    }
}

static void value(const PROPVARIANT &v) {
    printf("%u:", v.vt);
    if (v.vt == VT_EMPTY || v.vt == VT_NULL) return;
    if (v.vt & VT_VECTOR) {
        VARTYPE type = v.vt & ~VT_VECTOR;
        printf("[");
        for (ULONG k = 0; k < v.cac.cElems; k++) {
            if (k) printf(" ");
            element(type, (const char *)v.cac.pElems + k * element_bytes(type));
        }
        printf("]");
    } else if (v.vt & VT_ARRAY) {
        // dimensions, each [lower..upper] as SafeArrayCreate took them, then the elements in memory order
        VARTYPE type = v.vt & ~VT_ARRAY, kept = 0;
        SAFEARRAY *array = v.parray;
        UINT dimensions = SafeArrayGetDim(array);
        SafeArrayGetVartype(array, &kept);
        printf("array %u of %u size %u", dimensions, kept, SafeArrayGetElemsize(array));
        ULONG count = 1;
        for (UINT d = 1; d <= dimensions; d++) {
            LONG lower = 0, upper = 0;
            SafeArrayGetLBound(array, d, &lower);
            SafeArrayGetUBound(array, d, &upper);
            printf(" [%ld..%ld]", lower, upper);
            count *= (ULONG)(upper - lower + 1);
        }
        void *data = nullptr;
        SafeArrayAccessData(array, &data);
        printf(" {");
        for (ULONG k = 0; k < count; k++) {
            if (k) printf(" ");
            element(type, (const char *)data + k * element_bytes(type));
        }
        printf("}");
        SafeArrayUnaccessData(array);
    } else if (v.vt == VT_DECIMAL) {
        printf("decimal %u %u %lu %llu", v.decVal.scale, v.decVal.sign, v.decVal.Hi32, v.decVal.Lo64);
    } else if (v.vt == VT_STREAM || v.vt == VT_STREAMED_OBJECT) {
        char text[33] = {};
        ULONG got = 0;
        v.pStream->Read(text, 32, &got);
        printf("stream '%s'", text);
    } else if (v.vt == VT_STORAGE || v.vt == VT_STORED_OBJECT) {
        printf("storage");
    } else if (v.vt == VT_BLOB) {
        printf("blob %lu", v.blob.cbSize);
        hex(v.blob.pBlobData, v.blob.cbSize);
    } else if (v.vt == VT_CLSID) {
        element(VT_CLSID, v.puuid);
    } else if (v.vt == VT_CF) {
        element(VT_CF, v.pclipdata);
    } else {
        element(v.vt, &v.bVal);
    }
}

// every property of a set: id, name, value
static void properties(IPropertyStorage *set) {
    IEnumSTATPROPSTG *all;
    if (FAILED(set->Enum(&all))) return;
    STATPROPSTG stat;
    while (all->Next(1, &stat, nullptr) == S_OK) {
        PROPSPEC spec = id(stat.propid);
        PROPVARIANT v;
        set->ReadMultiple(1, &spec, &v);
        printf("  %lu ", stat.propid);
        wname(stat.lpwstrName);
        printf(" ");
        value(v);
        printf("\n");
        PropVariantClear(&v);
        CoTaskMemFree(stat.lpwstrName);
    }
    all->Release();
}

// every set of a storage: FMTID, class, flags, then its properties
static void show_sets(IStorage *storage) {
    IPropertySetStorage *sets = sets_of(storage);
    IEnumSTATPROPSETSTG *all;
    if (!sets || FAILED(sets->Enum(&all))) { printf(" no sets\n"); return; }
    STATPROPSETSTG stat;
    while (all->Next(1, &stat, nullptr) == S_OK) {
        printf(" SET %08lx class %08lx flags %lx\n", stat.fmtid.Data1, stat.clsid.Data1, stat.grfFlags);
        IPropertyStorage *set;
        if (SUCCEEDED(sets->Open(stat.fmtid, STGM_READ | STGM_SHARE_EXCLUSIVE, &set))) {
            properties(set);
            set->Release();
        }
    }
    all->Release();
    sets->Release();
}

static void write_one(IPropertyStorage *set, PROPSPEC spec, PROPVARIANT &v, PROPID first = 2) {
    HRESULT hr = set->WriteMultiple(1, &spec, &v, first);
    if (FAILED(hr)) printf("WRITE-FAILED %u %08lx\n", v.vt, hr);
}

// the fixture: the summary information (Unicode), an ANSI set with names (Windows' code page), a non-simple set,
// the document's summary and its user-defined properties
static int make(const wchar_t *name) {
    IStorage *storage;
    HRESULT hr = StgCreateDocfile(name, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
    if (FAILED(hr)) { printf("MAKE %08lx\n", hr); return 1; }
    IPropertySetStorage *sets = sets_of(storage);
    IPropertyStorage *set;
    PROPVARIANT v;
    if (SUCCEEDED(sets->Create(FMTID_SummaryInformation, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set))) {
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"Written by Windows"; write_one(set, id(PIDSI_TITLE), v);
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"properties.cpp"; write_one(set, id(PIDSI_AUTHOR), v);
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = 3; write_one(set, id(PIDSI_PAGECOUNT), v);
        PropVariantInit(&v); v.vt = VT_FILETIME; v.filetime.dwHighDateTime = 0x01DB0000; v.filetime.dwLowDateTime = 0x12345678;
        write_one(set, id(PIDSI_CREATE_DTM), v);
        set->Release();
    }
    if (SUCCEEDED(sets->Create(custom, &test_class, PROPSETFLAG_ANSI, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set))) {
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"plain words"; write_one(set, named(L"Caf\u00e9"), v, 100);
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = -7; write_one(set, named(L"Number"), v, 100);
        LPSTR words[2] = {(LPSTR)"one", (LPSTR)"three"};
        PropVariantInit(&v); v.vt = VT_VECTOR | VT_LPSTR; v.calpstr.cElems = 2; v.calpstr.pElems = words; write_one(set, id(9), v);
        PropVariantInit(&v); v.vt = VT_LPWSTR; v.pwszVal = (LPWSTR)L"wide"; write_one(set, id(10), v);
        set->Release();
    }
    if (SUCCEEDED(sets->Create(nonsimple, nullptr, PROPSETFLAG_NONSIMPLE, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set))) {
        PropVariantInit(&v); v.vt = VT_R8; v.dblVal = 0.25; write_one(set, id(2), v);
        set->Commit(STGC_DEFAULT);
        set->Release();
    }
    if (SUCCEEDED(sets->Create(FMTID_DocSummaryInformation, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set))) {
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"DJOS"; write_one(set, id(PIDDSI_COMPANY), v);
        set->Release();
    }
    if (SUCCEEDED(sets->Create(FMTID_UserDefinedProperties, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set))) {
        PropVariantInit(&v); v.vt = VT_LPWSTR; v.pwszVal = (LPWSTR)L"user"; write_one(set, named(L"Mine"), v);
        set->Release();
    }
    sets->Release();
    storage->Release();
    return 0;
}

static void show_file(const char *tag, const wchar_t *name) {
    IStorage *storage;
    HRESULT hr = StgOpenStorage(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage);
    printf("%s %08lx\n", tag, hr);
    if (SUCCEEDED(hr)) { show_sets(storage); storage->Release(); }
}

int main(int argc, char **argv) {
    CoInitialize(nullptr);
    setvbuf(stdout, nullptr, _IONBF, 0);
    if (argc == 3) {
        wchar_t name[MAX_PATH];
        MultiByteToWideChar(CP_ACP, 0, argv[2], -1, name, MAX_PATH);
        if (strcmp(argv[1], "make") == 0) return make(name);
        if (strcmp(argv[1], "show") == 0) { show_file("SHOW", name); return 0; }
    }
    HRESULT hr;
    PROPVARIANT v;

    // element names, both ways
    {
        static const FMTID *ids[] = {&custom, &FMTID_SummaryInformation, &FMTID_DocSummaryInformation, &FMTID_UserDefinedProperties, &other};
        for (const FMTID *fmtid : ids) {
            wchar_t name[32];
            hr = FmtIdToPropStgName(fmtid, name);
            FMTID back = {};
            HRESULT again = PropStgNameToFmtId(name, &back);
            printf("NAME %08lx \\%d%ls %08lx %d\n", hr, name[0], name + 1, again, memcmp(&back, fmtid, sizeof back) == 0);
        }
        FMTID back;
        hr = PropStgNameToFmtId((LPOLESTR)L"NoCodeFive", &back);
        printf("NAME-BAD %08lx\n", hr);
    }

    // a Unicode set: names given from propidNameFirst, its properties in their order, then its bytes
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        hr = sets->Create(custom, &test_class, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        printf("UNICODE %08lx\n", hr);
        PROPSPEC specs[8] = {id(2), id(7), named(L"Colour"), id(12), id(5), id(6), named(L"Size"), id(9)};
        PROPVARIANT values[8];
        for (auto &x : values) PropVariantInit(&x);
        values[0].vt = VT_LPSTR; values[0].pszVal = (char *)"Title";
        values[1].vt = VT_I4; values[1].lVal = -42;
        values[2].vt = VT_LPWSTR; values[2].pwszVal = (LPWSTR)L"Blue";
        values[3].vt = VT_FILETIME; values[3].filetime.dwLowDateTime = 0x11223344; values[3].filetime.dwHighDateTime = 0x01D00000;
        values[4].vt = VT_BOOL; values[4].boolVal = VARIANT_TRUE;
        values[5].vt = VT_R8; values[5].dblVal = 2.5;
        values[6].vt = VT_UI8; values[6].uhVal.QuadPart = 0x123456789ULL;
        values[7].vt = VT_CLSID; values[7].puuid = (CLSID *)&custom;
        hr = set->WriteMultiple(8, specs, values, 100);
        printf("UNICODE-WRITE %08lx\n", hr);
        PROPID seven = 7;
        LPWSTR seven_name = (LPWSTR)L"Seven";
        hr = set->WritePropertyNames(1, &seven, &seven_name);
        printf("UNICODE-NAMES %08lx\n", hr);
        PROPVARIANT read[8];
        hr = set->ReadMultiple(8, specs, read);
        printf("UNICODE-READ %08lx", hr);
        for (auto &x : read) { printf(" "); value(x); }
        printf("\n");
        FreePropVariantArray(8, read);
        properties(set);
        STATPROPSETSTG stat;
        set->Stat(&stat);
        printf("UNICODE-STAT %08lx %08lx flags %lx os %08lx\n", stat.fmtid.Data1, stat.clsid.Data1, stat.grfFlags, stat.dwOSVersion);
        hr = set->Commit(STGC_DEFAULT);
        printf("UNICODE-COMMIT %08lx\n", hr);
        set->Release();
        dump("UNICODE-BYTES", storage, custom);
        sets->Release();
        storage->Release();
    }

    // every type DJOS keeps, each written alone, read back, then the set's bytes (version 1 for INT and UINT)
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        sets->Create(other, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PROPVARIANT values[17];
        for (auto &x : values) PropVariantInit(&x);
        BSTR text = SysAllocString(L"bs");
        unsigned char blob[5] = {1, 2, 3, 4, 5};
        values[0].vt = VT_BSTR; values[0].bstrVal = text;
        values[1].vt = VT_BLOB; values[1].blob.cbSize = 5; values[1].blob.pBlobData = blob;
        values[2].vt = VT_I2; values[2].iVal = -2;
        values[3].vt = VT_UI1; values[3].bVal = 200;
        values[4].vt = VT_R4; values[4].fltVal = 1.5f;
        values[5].vt = VT_I8; values[5].hVal.QuadPart = -5;
        values[6].vt = VT_CY; values[6].cyVal.int64 = 12345;
        values[7].vt = VT_DATE; values[7].date = 3.25;
        values[8].vt = VT_ERROR; values[8].scode = (SCODE)0x80004005;
        values[9].vt = VT_UI4; values[9].ulVal = 77;
        values[10].vt = VT_INT; values[10].intVal = -9;
        values[11].vt = VT_UINT; values[11].uintVal = 9;
        LPSTR strings[2] = {(LPSTR)"ab", (LPSTR)"c"};
        values[12].vt = VT_VECTOR | VT_LPSTR; values[12].calpstr.cElems = 2; values[12].calpstr.pElems = strings;
        PROPVARIANT inner[2];
        PropVariantInit(&inner[0]); PropVariantInit(&inner[1]);
        inner[0].vt = VT_I4; inner[0].lVal = 1;
        inner[1].vt = VT_LPWSTR; inner[1].pwszVal = (LPWSTR)L"w";
        values[13].vt = VT_VECTOR | VT_VARIANT; values[13].capropvar.cElems = 2; values[13].capropvar.pElems = inner;
        unsigned char clip_bytes[3] = {9, 8, 7};
        CLIPDATA clip = {7, -1, clip_bytes};
        values[14].vt = VT_CF; values[14].pclipdata = &clip;
        LPWSTR wides[2] = {(LPWSTR)L"x", (LPWSTR)L"yz"};
        values[15].vt = VT_VECTOR | VT_LPWSTR; values[15].calpwstr.cElems = 2; values[15].calpwstr.pElems = wides;
        short shorts[3] = {1, -1, 300};
        values[16].vt = VT_VECTOR | VT_I2; values[16].cai.cElems = 3; values[16].cai.pElems = shorts;
        for (int k = 0; k < 17; k++) write_one(set, id(2 + k), values[k]);
        SysFreeString(text);
        properties(set);
        set->Release();
        dump("TYPES-BYTES", storage, other);
        sets->Release();
        storage->Release();
    }

    // an ANSI set: flags, values and names read back (its code page is the program's, so no bytes)
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        hr = sets->Create(custom, nullptr, PROPSETFLAG_ANSI, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"Title"; write_one(set, named(L"Colour"), v, 100);
        PropVariantInit(&v); v.vt = VT_LPWSTR; v.pwszVal = (LPWSTR)L"Blue"; write_one(set, id(3), v);
        STATPROPSETSTG stat;
        set->Stat(&stat);
        printf("ANSI %08lx flags %lx\n", hr, stat.grfFlags);
        properties(set);
        set->Release();
        sets->Open(custom, STGM_READ | STGM_SHARE_EXCLUSIVE, &set);
        printf("ANSI-AGAIN\n");
        properties(set);
        set->Release();
        sets->Release();
        storage->Release();
    }

    // names and IDs
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        sets->Create(other, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = 1;
        PROPSPEC spec;
        spec = id(0); hr = set->WriteMultiple(1, &spec, &v, 50); printf("RULE write-0 %08lx\n", hr);
        spec = id(1); hr = set->WriteMultiple(1, &spec, &v, 50); printf("RULE write-1 %08lx\n", hr);
        spec = id(0x80000000); hr = set->WriteMultiple(1, &spec, &v, 50); printf("RULE write-locale %08lx\n", hr);
        spec = named(L"Fresh"); hr = set->WriteMultiple(1, &spec, &v, 1); printf("RULE first-1 %08lx\n", hr);
        hr = set->WriteMultiple(1, &spec, &v, 0x80000000); printf("RULE first-high %08lx\n", hr);
        spec = named(L"Hue"); hr = set->WriteMultiple(1, &spec, &v, 50); printf("RULE by-name %08lx\n", hr);
        spec = named(L"HUE"); v.lVal = 9; hr = set->WriteMultiple(1, &spec, &v, 90); printf("RULE same-name %08lx\n", hr);
        spec = named(L"Two"); hr = set->WriteMultiple(1, &spec, &v, 50); printf("RULE next-id %08lx\n", hr);
        PROPSPEC missing[2] = {id(33), named(L"Nope")};
        PROPVARIANT got[2];
        got[0].vt = 77; got[1].vt = 77;
        hr = set->ReadMultiple(2, missing, got);
        printf("RULE read-missing %08lx %u %u\n", hr, got[0].vt, got[1].vt);
        PROPSPEC some[2] = {named(L"hue"), id(33)};
        got[0].vt = 77; got[1].vt = 77;
        hr = set->ReadMultiple(2, some, got);
        printf("RULE read-some %08lx %u %ld %u\n", hr, got[0].vt, got[0].lVal, got[1].vt);
        PROPSPEC codepage = id(1);
        hr = set->ReadMultiple(1, &codepage, got);
        printf("RULE read-codepage %08lx %u %d\n", hr, got[0].vt, got[0].iVal);
        PROPID ids[2] = {50, 33};
        LPWSTR names[2] = {nullptr, nullptr};
        hr = set->ReadPropertyNames(2, ids, names);
        printf("RULE names %08lx %ls %d\n", hr, names[0] ? names[0] : L"-", names[1] == nullptr);
        CoTaskMemFree(names[0]);
        hr = set->ReadPropertyNames(1, ids + 1, names);
        printf("RULE names-missing %08lx\n", hr);
        PROPID moved = 60;
        LPWSTR name = (LPWSTR)L"HUE";
        hr = set->WritePropertyNames(1, &moved, &name);
        printf("RULE move-name %08lx\n", hr);
        name = (LPWSTR)L"";
        hr = set->WritePropertyNames(1, &moved, &name);
        printf("RULE empty-name %08lx\n", hr);
        PROPID zero = 0;
        name = (LPWSTR)L"Zero";
        hr = set->WritePropertyNames(1, &zero, &name);
        printf("RULE name-0 %08lx\n", hr);
        PropVariantInit(&v);
        spec = named(L"Two");
        hr = set->WriteMultiple(1, &spec, &v, 2);
        printf("RULE write-empty %08lx", hr);
        hr = set->ReadMultiple(1, &spec, got);
        printf(" read %08lx\n", hr);
        PROPID fifty = 50;
        hr = set->DeletePropertyNames(1, &fifty);
        printf("RULE delete-name %08lx", hr);
        hr = set->DeletePropertyNames(1, ids + 1);
        printf(" missing %08lx\n", hr);
        spec = id(50);
        hr = set->DeleteMultiple(1, &spec);
        printf("RULE delete %08lx", hr);
        hr = set->DeleteMultiple(2, missing);
        printf(" missing %08lx\n", hr);
        PROPID all[4] = {0, 50, 51, 60};
        LPWSTR all_names[4] = {};
        hr = set->ReadPropertyNames(4, all, all_names);
        printf("RULE all-names %08lx", hr);
        for (auto &n : all_names) { printf(" %ls", n ? n : L"-"); CoTaskMemFree(n); }
        printf("\n");
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = 4;
        spec = named(L"Two");
        hr = set->WriteMultiple(1, &spec, &v, 2);
        printf("RULE reuse %08lx\n", hr);
        properties(set);
        set->Release();
        sets->Release();
        storage->Release();
    }

    // a case-sensitive set (version 1), names apart by case, an I1, a UI2, a vector; a set without names
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        hr = sets->Create(cased, nullptr, PROPSETFLAG_CASE_SENSITIVE, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PROPSPEC specs[3] = {named(L"Abc"), named(L"abc"), id(3)};
        PROPVARIANT values[3];
        for (auto &x : values) PropVariantInit(&x);
        values[0].vt = VT_I1; values[0].cVal = -3;
        values[1].vt = VT_UI2; values[1].uiVal = 9;
        LONG longs[3] = {1, 2, 3};
        values[2].vt = VT_VECTOR | VT_I4; values[2].cal.cElems = 3; values[2].cal.pElems = longs;
        HRESULT written = set->WriteMultiple(3, specs, values, 10);
        STATPROPSETSTG stat;
        set->Stat(&stat);
        printf("CASE %08lx %08lx flags %lx\n", hr, written, stat.grfFlags);
        set->Release();
        dump("CASE-BYTES", storage, cased);
        sets->Create(other, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PROPSPEC plain[2] = {id(4), id(5)};
        values[0].vt = VT_I4; values[0].lVal = 1;
        values[1].vt = VT_LPSTR; values[1].pszVal = (char *)"x";
        set->WriteMultiple(2, plain, values, 2);
        set->Release();
        dump("UNNAMED-BYTES", storage, other);
        sets->Release();
        storage->Release();
    }

    // a storage's sets: made again only with STGM_CREATE, opened, enumerated in its elements' order, deleted; one
    // opened to read refuses changes
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        static const FMTID *ids[] = {&custom, &FMTID_SummaryInformation, &cased};
        for (const FMTID *fmtid : ids) {
            sets->Create(*fmtid, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
            set->Release();
        }
        hr = sets->Create(custom, nullptr, PROPSETFLAG_DEFAULT, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        printf("SETS again %08lx", hr);
        hr = sets->Open(other, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        printf(" missing %08lx\n", hr);
        IEnumSTATPROPSETSTG *all;
        sets->Enum(&all);
        STATPROPSETSTG stat;
        printf("SETS");
        while (all->Next(1, &stat, nullptr) == S_OK) printf(" %08lx/%lx", stat.fmtid.Data1, stat.grfFlags);
        printf("\n");
        all->Release();
        hr = sets->Delete(FMTID_SummaryInformation);
        printf("SETS delete %08lx", hr);
        hr = sets->Delete(FMTID_SummaryInformation);
        printf(" again %08lx\n", hr);
        sets->Open(custom, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = 5;
        write_one(set, id(4), v);
        set->Release();
        hr = sets->Open(custom, STGM_READ | STGM_SHARE_EXCLUSIVE, &set);
        printf("READ-ONLY open %08lx", hr);
        PROPSPEC spec = id(4);
        hr = set->WriteMultiple(1, &spec, &v, 2); printf(" write %08lx", hr);
        hr = set->DeleteMultiple(1, &spec); printf(" delete %08lx", hr);
        PROPID four = 4;
        LPWSTR name = (LPWSTR)L"z";
        hr = set->WritePropertyNames(1, &four, &name); printf(" names %08lx", hr);
        hr = set->Commit(STGC_DEFAULT); printf(" commit %08lx", hr);
        hr = set->SetClass(test_class); printf(" class %08lx\n", hr);
        set->Stat(&stat);
        printf("READ-ONLY stat flags %lx zero-times %d os %08lx\n", stat.grfFlags,
               stat.mtime.dwHighDateTime == 0 && stat.ctime.dwHighDateTime == 0 && stat.atime.dwHighDateTime == 0, stat.dwOSVersion);
        properties(set);
        set->Release();
        sets->Release();
        storage->Release();
    }

    // a non-simple set, the user-defined properties beside the document's, a set's class
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        hr = sets->Create(nonsimple, nullptr, PROPSETFLAG_NONSIMPLE, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = 2;
        write_one(set, id(2), v);
        HRESULT committed = set->Commit(STGC_DEFAULT);
        STATPROPSETSTG stat;
        set->Stat(&stat);
        printf("NONSIMPLE %08lx %08lx flags %lx\n", hr, committed, stat.grfFlags);
        set->Release();
        sets->Open(nonsimple, STGM_READ | STGM_SHARE_EXCLUSIVE, &set);
        properties(set);
        set->Release();
        sets->Create(FMTID_DocSummaryInformation, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"DJOS";
        write_one(set, id(PIDDSI_COMPANY), v);
        set->Release();
        hr = sets->Create(FMTID_UserDefinedProperties, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_LPWSTR; v.pwszVal = (LPWSTR)L"user";
        write_one(set, named(L"Mine"), v);
        set->Release();
        printf("USER %08lx\n", hr);
        dump("USER-BYTES", storage, FMTID_DocSummaryInformation);
        show_sets(storage);
        sets->Create(custom, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        hr = set->SetClass(test_class);
        set->Release();
        sets->Open(custom, STGM_READ | STGM_SHARE_EXCLUSIVE, &set);
        set->Stat(&stat);
        printf("CLASS %08lx %08lx\n", hr, stat.clsid.Data1);
        set->Release();
        sets->Release();
        storage->Release();
    }

    // a set in a file, opened again; through StgCreateStorageEx and StgOpenStorageEx; StgCreatePropSetStg
    {
        IStorage *storage;
        StgCreateDocfile(L"props.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
        IPropertySetStorage *sets = nullptr;
        hr = StgCreatePropSetStg(storage, 0, &sets);
        IPropertyStorage *set;
        sets->Create(FMTID_SummaryInformation, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"In a file";
        write_one(set, id(PIDSI_TITLE), v);
        set->Release();
        sets->Release();
        storage->Release();
        printf("FILE %08lx\n", hr);
        show_file("FILE-AGAIN", L"props.stg");
        void *object = nullptr;
        hr = StgOpenStorageEx(L"props.stg", STGM_READWRITE | STGM_SHARE_EXCLUSIVE, STGFMT_DOCFILE, 0, nullptr, nullptr,
                              IID_IPropertySetStorage, &object);
        printf("FILE-EX %08lx", hr);
        if (object) {
            sets = (IPropertySetStorage *)object;
            if (SUCCEEDED(sets->Open(FMTID_SummaryInformation, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set))) {
                PropVariantInit(&v); v.vt = VT_I4; v.lVal = 12;
                write_one(set, id(PIDSI_PAGECOUNT), v);
                set->Release();
            }
            sets->Release();
        }
        printf("\n");
        show_file("FILE-EX-AGAIN", L"props.stg");
        DeleteFileW(L"props.stg");
    }

    // a set on a stream (StgCreatePropStg, StgOpenPropStg)
    {
        IStream *stream;
        CreateStreamOnHGlobal(nullptr, TRUE, &stream);
        IPropertyStorage *set;
        hr = StgCreatePropStg(stream, other, &test_class, PROPSETFLAG_DEFAULT, 0, &set);
        printf("STREAM %08lx", hr);
        if (SUCCEEDED(hr)) {
            PropVariantInit(&v); v.vt = VT_I4; v.lVal = 33;
            write_one(set, id(2), v);
            set->Commit(STGC_DEFAULT);
            set->Release();
            LARGE_INTEGER start = {};
            stream->Seek(start, STREAM_SEEK_SET, nullptr);
            unsigned char bytes[512];
            ULONG got = 0;
            stream->Read(bytes, sizeof bytes, &got);
            printf(" %lu", got);
            hex(bytes, got);
            printf("\n");
            hr = StgOpenPropStg(stream, other, PROPSETFLAG_DEFAULT, 0, &set);
            printf("STREAM-OPEN %08lx\n", hr);
            if (SUCCEEDED(hr)) { properties(set); set->Release(); }
        } else printf("\n");
        stream->Release();
    }

    // PROPVARIANTs and BSTRs
    {
        LPWSTR wides[2] = {(LPWSTR)L"one", (LPWSTR)L"two"};
        PROPVARIANT source, copy;
        PropVariantInit(&source);
        source.vt = VT_VECTOR | VT_LPWSTR; source.calpwstr.cElems = 2; source.calpwstr.pElems = wides;
        hr = PropVariantCopy(&copy, &source);
        printf("COPY %08lx ", hr);
        value(copy);
        printf(" apart %d", copy.calpwstr.pElems != wides && copy.calpwstr.pElems[0] != wides[0]);
        hr = PropVariantClear(&copy);
        printf(" clear %08lx %u\n", hr, copy.vt);
        BSTR text = SysAllocString(L"hello");
        BSTR part = SysAllocStringLen(L"hello", 3);
        printf("BSTR %u %u %ls %u\n", SysStringLen(text), SysStringByteLen(text), part, SysStringLen(part));
        SysFreeString(text);
        SysFreeString(part);
    }

    // deleting leaves the pair table room for one more, however many go
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        sets->Create(other, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PROPSPEC specs[6];
        PROPVARIANT values[6];
        for (int k = 0; k < 6; k++) { specs[k] = id(2 + k); PropVariantInit(&values[k]); values[k].vt = VT_I4; values[k].lVal = k; }
        set->WriteMultiple(6, specs, values, 2);
        set->Release();
        sets->Open(other, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        hr = set->DeleteMultiple(2, specs + 1);
        set->Release();
        printf("DELETE-ROOM %08lx\n", hr);
        dump("DELETE-ROOM-BYTES", storage, other);
        sets->Open(other, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v);
        write_one(set, id(4), v);
        set->Release();
        dump("DELETE-EMPTY-BYTES", storage, other);
        sets->Open(other, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = 9;
        write_one(set, id(40), v);
        set->Release();
        dump("DELETE-ADD-BYTES", storage, other);
        sets->Release();
        storage->Release();
    }

    // a set that shrinks while open keeps its stream's size (Windows' Commit after a shrink is left out: it keeps the
    // old bytes after the set one time and not the next)
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        sets->Create(other, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_LPSTR; v.pszVal = (char *)"a long string of forty characters......";
        write_one(set, id(2), v);
        v.pszVal = (char *)"short";
        write_one(set, id(2), v);
        set->Release();
        dump("SHRINK-OPEN", storage, other);
        sets->Open(other, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        v.pszVal = (char *)"x";
        write_one(set, id(2), v);
        set->Release();
        dump("SHRINK-REOPEN", storage, other);
        sets->Open(other, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        v.pszVal = (char *)"a long string of forty characters......";
        write_one(set, id(2), v);
        set->Commit(STGC_DEFAULT);
        set->Release();
        dump("SHRINK-COMMIT", storage, other);
        sets->Release();
        storage->Release();
    }

    // a DECIMAL alone, then arrays: of I4 in two dimensions, BSTRs, VARIANTs, I2s, a DECIMAL beside them
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        sets->Create(custom, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_DECIMAL;
        v.decVal.scale = 2; v.decVal.sign = DECIMAL_NEG; v.decVal.Hi32 = 1; v.decVal.Lo64 = 12345;
        write_one(set, id(2), v);
        set->Release();
        dump("DECIMAL-BYTES", storage, custom);
        sets->Create(other, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        SAFEARRAYBOUND grid[2] = {{3, 0}, {2, 1}};
        SAFEARRAY *numbers = SafeArrayCreate(VT_I4, 2, grid);
        LONG at[2];
        HRESULT put = S_OK;
        for (LONG i = 0; i < 3; i++)
            for (LONG j = 1; j < 3; j++) {
                at[0] = i; at[1] = j;
                LONG n = i * 10 + j;
                put |= SafeArrayPutElement(numbers, at, &n);
            }
        at[0] = 3; at[1] = 1;
        LONG n = 0;
        HRESULT outside = SafeArrayPutElement(numbers, at, &n);
        at[0] = 2; at[1] = 1;
        HRESULT got = SafeArrayGetElement(numbers, at, &n);
        void *pointer = nullptr;
        SafeArrayPtrOfIndex(numbers, at, &pointer);
        void *data = nullptr;
        SafeArrayAccessData(numbers, &data);
        HRESULT locked = SafeArrayDestroy(numbers);
        SafeArrayUnaccessData(numbers);
        HRESULT unlocked = SafeArrayUnlock(numbers);
        LONG bound = 0;
        HRESULT badDimension = SafeArrayGetLBound(numbers, 3, &bound);
        printf("SAFEARRAY put %08lx outside %08lx get %08lx %ld offset %lld locked %08lx unlock %08lx dimension %08lx\n", put,
               outside, got, n, (long long)((char *)pointer - (char *)data), locked, unlocked, badDimension);
        SAFEARRAYBOUND pair = {2, 5};
        SAFEARRAY *words = SafeArrayCreate(VT_BSTR, 1, &pair);
        LONG five = 5, six = 6;
        BSTR ab = SysAllocString(L"ab"), cde = SysAllocString(L"cde");
        SafeArrayPutElement(words, &five, ab);
        SafeArrayPutElement(words, &six, cde);
        SAFEARRAY *mixed = SafeArrayCreate(VT_VARIANT, 1, &pair);
        VARIANT item;
        VariantInit(&item); item.vt = VT_I2; item.iVal = 7;
        SafeArrayPutElement(mixed, &five, &item);
        item.vt = VT_BSTR; item.bstrVal = ab;
        SafeArrayPutElement(mixed, &six, &item);
        SAFEARRAY *shorts = SafeArrayCreateVector(VT_I2, -1, 3);
        short values3[3] = {1, -1, 300};
        for (LONG k = 0; k < 3; k++) { LONG index = k - 1; SafeArrayPutElement(shorts, &index, &values3[k]); }
        SAFEARRAY *copy = nullptr;
        SafeArrayCopy(words, &copy);
        BSTR second = nullptr;
        SafeArrayGetElement(copy, &six, &second);
        printf("SAFEARRAY copy '%ls' %u\n", second, SysStringLen(second));
        SysFreeString(second);
        SafeArrayDestroy(copy);
        PROPSPEC specs[5] = {id(2), id(3), id(4), id(5), id(6)};
        PROPVARIANT values[5];
        for (auto &x : values) PropVariantInit(&x);
        values[0].vt = VT_ARRAY | VT_I4; values[0].parray = numbers;
        values[1].vt = VT_ARRAY | VT_BSTR; values[1].parray = words;
        values[2].vt = VT_ARRAY | VT_VARIANT; values[2].parray = mixed;
        values[3].vt = VT_ARRAY | VT_I2; values[3].parray = shorts;
        values[4].vt = VT_DECIMAL; values[4].decVal.scale = 1; values[4].decVal.Lo64 = 5;
        hr = set->WriteMultiple(5, specs, values, 2);
        printf("ARRAYS %08lx\n", hr);
        PROPVARIANT copied;
        hr = PropVariantCopy(&copied, &values[1]);
        printf("ARRAYS copy %08lx ", hr);
        value(copied);
        printf(" apart %d\n", copied.parray != values[1].parray);
        PropVariantClear(&copied);
        VARIANT plain, again;
        VariantInit(&plain); VariantInit(&again);
        plain.vt = VT_ARRAY | VT_VARIANT; plain.parray = mixed;
        hr = VariantCopy(&again, &plain);
        printf("ARRAYS variant-copy %08lx %u apart %d", hr, again.vt, again.parray != mixed);
        hr = VariantClear(&again);
        printf(" clear %08lx %u\n", hr, again.vt);
        SysFreeString(ab);
        SysFreeString(cde);
        FreePropVariantArray(5, values);
        properties(set);
        set->Release();
        dump("ARRAYS-BYTES", storage, other);
        sets->Release();
        storage->Release();
    }

    // a non-simple set's streams and storages: each kept in an element propN beside CONTENTS, read back opened on it
    {
        IStorage *storage = temporary();
        IPropertySetStorage *sets = sets_of(storage);
        IPropertyStorage *set;
        sets->Create(nonsimple, nullptr, PROPSETFLAG_NONSIMPLE, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        IStream *data;
        CreateStreamOnHGlobal(nullptr, TRUE, &data);
        data->Write("hello", 5, nullptr);
        LARGE_INTEGER one = {};
        one.QuadPart = 1;
        data->Seek(one, STREAM_SEEK_SET, nullptr);
        IStorage *inner = temporary();
        IStream *inside;
        inner->CreateStream(L"Inside", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &inside);
        inside->Write("xyz", 3, nullptr);
        inside->Release();
        Bytes own;
        own.Write("--mine", 6, nullptr);
        own.position = 2;                     // copied from here (its CopyTo), as a DJOS stream from its position
        PROPSPEC specs[4] = {id(2), id(3), id(4), id(5)};
        PROPVARIANT values[4];
        for (auto &x : values) PropVariantInit(&x);
        values[0].vt = VT_STREAM; values[0].pStream = data;
        values[1].vt = VT_STORAGE; values[1].pStorage = inner;
        values[2].vt = VT_I4; values[2].lVal = 5;
        values[3].vt = VT_STREAM; values[3].pStream = &own;
        hr = set->WriteMultiple(4, specs, values, 2);
        ULARGE_INTEGER where = {};
        LARGE_INTEGER none = {};
        data->Seek(none, STREAM_SEEK_CUR, &where);
        printf("INDIRECT %08lx refs %ld positions %llu %lu\n", hr, own.refs, where.QuadPart, own.position);
        data->Release();
        inner->Release();
        PROPVARIANT read[2];
        hr = set->ReadMultiple(2, specs, read);
        printf("INDIRECT-READ %08lx %u %u", hr, read[0].vt, read[1].vt);
        if (read[0].vt == VT_STREAM) {
            char text[16] = {};
            ULONG count = 0;
            read[0].pStream->Read(text, 15, &count);
            STATSTG stat;
            read[0].pStream->Stat(&stat, STATFLAG_DEFAULT);
            printf(" stream '%s' %ls mode %lx", text, stat.pwcsName, stat.grfMode);
            CoTaskMemFree(stat.pwcsName);
            hr = read[0].pStream->Write("Z", 1, nullptr);
            printf(" write %08lx", hr);
        }
        if (read[1].vt == VT_STORAGE) {
            IStream *opened = nullptr;
            hr = read[1].pStorage->OpenStream(L"Inside", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &opened);
            char text[16] = {};
            ULONG count = 0;
            if (opened) { opened->Read(text, 15, &count); opened->Release(); }
            STATSTG stat;
            read[1].pStorage->Stat(&stat, STATFLAG_DEFAULT);
            printf(" storage %08lx '%s' %ls", hr, text, stat.pwcsName);
            CoTaskMemFree(stat.pwcsName);
        }
        printf("\n");
        FreePropVariantArray(2, read);
        properties(set);
        set->Commit(STGC_DEFAULT);
        set->Release();
        dump("INDIRECT-BYTES", storage, nonsimple);
        wchar_t name[32];
        FmtIdToPropStgName(&nonsimple, name);
        IStorage *element;
        storage->OpenStorage(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &element);
        auto list = [](const char *label, IStorage *element) {
            IEnumSTATSTG *all;
            element->EnumElements(0, nullptr, 0, &all);
            STATSTG stat;
            printf("%s", label);
            while (all->Next(1, &stat, nullptr) == S_OK) {
                printf(" %ls/%lu/%llu", stat.pwcsName, stat.type, stat.cbSize.QuadPart);
                CoTaskMemFree(stat.pwcsName);
            }
            printf("\n");
            all->Release();
        };
        list("INDIRECT-ELEMENTS", element);
        element->Release();
        sets->Open(nonsimple, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v);
        hr = set->WriteMultiple(1, specs, &v, 2);
        HRESULT deleted = set->DeleteMultiple(1, specs + 3);
        set->Release();
        storage->OpenStorage(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &element);
        printf("INDIRECT-DELETE %08lx %08lx\n", hr, deleted);
        list("INDIRECT-LEFT", element);
        element->Release();
        // a versioned stream: its GUID kept beside the element's name; VT_UNKNOWN, VT_DISPATCH, arrays of them refused
        sets->Open(nonsimple, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        own.position = 2;
        VERSIONEDSTREAM versioned;
        versioned.guidVersion = custom;
        versioned.pStream = &own;
        PropVariantInit(&v); v.vt = VT_VERSIONED_STREAM; v.pVersionedStream = &versioned;
        hr = set->WriteMultiple(1, specs + 2, &v, 2);
        printf("VERSIONED %08lx", hr);
        PropVariantInit(&v); v.vt = VT_UNKNOWN; v.punkVal = &own;
        printf(" unknown %08lx", set->WriteMultiple(1, specs, &v, 2));
        v.vt = VT_DISPATCH;
        printf(" dispatch %08lx", set->WriteMultiple(1, specs, &v, 2));
        SAFEARRAYBOUND single = {1, 0};
        v.vt = VT_ARRAY | VT_UNKNOWN; v.parray = SafeArrayCreate(VT_I4, 1, &single);
        printf(" unknowns %08lx", set->WriteMultiple(1, specs, &v, 2));
        v.vt = VT_ARRAY | VT_RECORD;
        printf(" records %08lx", set->WriteMultiple(1, specs, &v, 2));
        SafeArrayDestroy(v.parray);
        PROPVARIANT back;
        hr = set->ReadMultiple(1, specs + 2, &back);
        printf(" read %08lx %u", hr, back.vt);
        if (back.vt == VT_VERSIONED_STREAM) {
            wchar_t guid[64];
            StringFromGUID2(back.pVersionedStream->guidVersion, guid, 64);
            char text[16] = {};
            ULONG count = 0;
            back.pVersionedStream->pStream->Read(text, 15, &count);
            printf(" %ls '%s'", guid, text);
            PROPVARIANT copy;
            PropVariantCopy(&copy, &back);
            printf(" copy %d", copy.pVersionedStream != back.pVersionedStream && copy.pVersionedStream->pStream == back.pVersionedStream->pStream);
            PropVariantClear(&copy);
        }
        printf("\n");
        PropVariantClear(&back);
        set->Release();
        dump("VERSIONED-BYTES", storage, nonsimple);
        sets->Create(custom, nullptr, PROPSETFLAG_DEFAULT, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, &set);
        PropVariantInit(&v); v.vt = VT_STREAM; v.pStream = &own;
        hr = set->WriteMultiple(1, specs, &v, 2);
        v.vt = VT_VERSIONED_STREAM; v.pVersionedStream = &versioned;
        HRESULT versionedSimple = set->WriteMultiple(1, specs, &v, 2);
        set->Release();
        printf("INDIRECT-SIMPLE %08lx %08lx refs %ld\n", hr, versionedSimple, own.refs);
        sets->Release();
        storage->Release();
    }

    // a set on the program's own stream: written at Commit and Release, read back
    {
        Bytes own;
        IPropertyStorage *set;
        hr = StgCreatePropStg(&own, other, &test_class, PROPSETFLAG_DEFAULT, 0, &set);
        printf("OWN %08lx", hr);
        PropVariantInit(&v); v.vt = VT_I4; v.lVal = 33;
        write_one(set, id(2), v);
        hr = set->Commit(STGC_DEFAULT);
        printf(" commit %08lx %lu", hr, own.size);
        hex(own.data, own.size);
        printf("\n");
        PropVariantInit(&v); v.vt = VT_LPWSTR; v.pwszVal = (LPWSTR)L"more";
        write_one(set, id(3), v);
        set->Release();
        printf("OWN released refs %ld size %lu\n", own.refs, own.size);
        hr = StgOpenPropStg(&own, other, PROPSETFLAG_DEFAULT, 0, &set);
        printf("OWN-OPEN %08lx\n", hr);
        if (SUCCEEDED(hr)) { properties(set); set->Release(); }
        printf("OWN-OPEN refs %ld\n", own.refs);
    }

    // a non-simple set in the program's own storage: CONTENTS and the elements made and opened through its methods
    {
        IStorage *inner = temporary();
        Delegate mine(inner);
        IPropertyStorage *set;
        hr = StgCreatePropStg(&mine, nonsimple, nullptr, PROPSETFLAG_NONSIMPLE, 0, &set);
        printf("OWN-STORAGE %08lx", hr);
        IStream *data;
        CreateStreamOnHGlobal(nullptr, TRUE, &data);
        data->Write("abc", 3, nullptr);
        LARGE_INTEGER zero = {};
        data->Seek(zero, STREAM_SEEK_SET, nullptr);
        IStorage *held = temporary();
        IStream *inside;
        held->CreateStream(L"In", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &inside);
        inside->Write("q", 1, nullptr);
        inside->Release();
        PROPSPEC specs[3] = {id(2), id(3), id(4)};
        PROPVARIANT values[3];
        for (auto &x : values) PropVariantInit(&x);
        values[0].vt = VT_I4; values[0].lVal = 7;
        values[1].vt = VT_STREAM; values[1].pStream = data;
        values[2].vt = VT_STORAGE; values[2].pStorage = held;
        hr = set->WriteMultiple(3, specs, values, 2);
        printf(" write %08lx", hr);
        hr = set->Commit(STGC_DEFAULT);
        set->Release();
        data->Release();
        held->Release();
        printf(" commit %08lx refs %ld\n", hr, mine.refs);
        IEnumSTATSTG *all;
        inner->EnumElements(0, nullptr, 0, &all);
        STATSTG stat;
        printf("OWN-STORAGE-ELEMENTS");
        while (all->Next(1, &stat, nullptr) == S_OK) {
            printf(" %ls/%lu/%llu", stat.pwcsName, stat.type, stat.cbSize.QuadPart);
            CoTaskMemFree(stat.pwcsName);
        }
        printf("\n");
        all->Release();
        hr = StgOpenPropStg(&mine, nonsimple, PROPSETFLAG_NONSIMPLE, 0, &set);
        printf("OWN-STORAGE-OPEN %08lx", hr);
        if (SUCCEEDED(hr)) {
            PROPVARIANT read[3];
            hr = set->ReadMultiple(3, specs, read);
            printf(" read %08lx %u %u %u", hr, read[0].vt, read[1].vt, read[2].vt);
            if (read[1].vt == VT_STREAM) {
                char text[8] = {};
                ULONG count = 0;
                read[1].pStream->Read(text, 7, &count);
                printf(" '%s'", text);
            }
            if (read[2].vt == VT_STORAGE) {
                IStream *opened = nullptr;
                hr = read[2].pStorage->OpenStream(L"In", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &opened);
                char text[8] = {};
                ULONG count = 0;
                if (opened) { opened->Read(text, 7, &count); opened->Release(); }
                printf(" %08lx '%s'", hr, text);
            }
            FreePropVariantArray(3, read);
            PropVariantInit(&v);
            hr = set->WriteMultiple(1, specs + 1, &v, 2);
            printf(" delete %08lx", hr);
            set->Release();
        }
        IStream *gone = nullptr;
        hr = inner->OpenStream(L"prop3", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &gone);
        if (gone) gone->Release();
        printf(" prop3 %08lx refs %ld\n", hr, mine.refs);
        hr = StgOpenPropStg(&mine, custom, PROPSETFLAG_NONSIMPLE, 0, &set);
        printf("OWN-STORAGE-MISSING %08lx\n", hr);
        inner->Release();
    }

    show_file("WINDOWS", L"windows-props.stg");
    printf("END\n");
    return 0;
}
