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
    HRESULT hr = storage->OpenStream(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream);
    if (FAILED(hr)) {
        IStorage *inner;
        if (SUCCEEDED(storage->OpenStorage(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &inner))) {
            hr = inner->OpenStream(L"CONTENTS", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream);
            inner->Release();
        }
    }
    printf("%s %08lx", label, hr);
    if (stream) {
        unsigned char bytes[4096];
        ULONG got = 0;
        stream->Read(bytes, sizeof bytes, &got);
        stream->Release();
        printf(" %lu", got);
        hex(bytes, got);
    }
    printf("\n");
}

static void value(const PROPVARIANT &v);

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
    default: printf("?");
    }
}

static size_t element_bytes(VARTYPE type) {
    switch (type) {
    case VT_I1: case VT_UI1: return 1;
    case VT_I2: case VT_UI2: case VT_BOOL: return 2;
    case VT_I4: case VT_UI4: case VT_R4: case VT_ERROR: return 4;
    case VT_CLSID: return 16;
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

    show_file("WINDOWS", L"windows-props.stg");
    printf("END\n");
    return 0;
}
