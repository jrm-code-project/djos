// Compound files (DJOS D166): structured storage written to files and ILockBytes and read back.
// "storage make FILE" writes the fixture a run reads (made by Windows: clc-tests/win32/windows.stg); "storage show
// FILE" prints a compound file's tree; "storage" runs the test: a docfile made, closed without a Commit (direct
// mode writes through), checked by StgIsStorageFile, refused without STGM_CREATE, opened and printed, changed and
// printed, transacted (Revert, Commit, a release without one), on an ILockBytes on an HGLOBAL and on the program's
// own ILockBytes, a temporary docfile, element times and an SNB exclusion, CopyTo's exclusions and merging, a
// priority open, the formats other than docfiles (run on a FAT volume to compare: DJOS's volumes are such), a file
// root's times, then the fixture Windows wrote.
#include <windows.h>
#include <ole2.h>
#include <propidl.h>
#include <stdio.h>
#include <string.h>
#include <vector>

static const CLSID test_class = {0x12345678, 0x9ABC, 0xDEF0, {1, 2, 3, 4, 5, 6, 7, 8}};

static unsigned hash_bytes(const unsigned char *bytes, size_t count) {
    unsigned h = 2166136261u;
    for (size_t k = 0; k < count; k++) h = (h ^ bytes[k]) * 16777619u;
    return h;
}

static void write_stream(IStorage *storage, const wchar_t *name, size_t count, unsigned seed) {
    IStream *stream;
    HRESULT hr = storage->CreateStream(name, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &stream);
    if (FAILED(hr)) { printf("CREATE-STREAM %ls %08lx\n", name, hr); return; }
    std::vector<unsigned char> bytes(count);
    for (size_t k = 0; k < count; k++) bytes[k] = (unsigned char)(k * 7 + seed);
    ULONG written = 0;
    if (count) stream->Write(bytes.data(), (ULONG)count, &written);
    stream->Release();
}

static void fill(IStorage *storage, bool big) {
    WriteClassStg(storage, test_class);
    storage->SetStateBits(5, 0xFFFFFFFF);
    write_stream(storage, L"Small", 21, 3);
    write_stream(storage, L"Empty", 0, 0);
    if (big) write_stream(storage, L"Large", 5000, 11);
    IStorage *sub;
    if (SUCCEEDED(storage->CreateStorage(L"Sub", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &sub))) {
        sub->SetStateBits(9, 0xFFFFFFFF);
        write_stream(sub, L"Inner", 100, 5);
        IStorage *deeper;
        if (SUCCEEDED(sub->CreateStorage(L"Deeper", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &deeper))) {
            write_stream(deeper, L"Leaf", big ? 4096 : 4095, 1);
            deeper->Release();
        }
        sub->Release();
    }
    if (big)
        for (int k = 0; k < 20; k++) {
            wchar_t name[8];
            swprintf(name, 8, L"S%02d", k);
            write_stream(storage, name, k * 37, k);
        }
}

static void show(IStorage *storage, int depth) {
    STATSTG stat;
    storage->Stat(&stat, STATFLAG_NONAME);
    printf("%*s[class %02x bits %lu]\n", depth * 2, "", ((unsigned char *)&stat.clsid)[0], stat.grfStateBits);
    IEnumSTATSTG *elements;
    if (FAILED(storage->EnumElements(0, nullptr, 0, &elements))) { printf("ENUM failed\n"); return; }
    STATSTG element;
    while (elements->Next(1, &element, nullptr) == S_OK) {
        if (element.type == STGTY_STREAM) {
            IStream *stream;
            unsigned h = 0;
            if (SUCCEEDED(storage->OpenStream(element.pwcsName, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream))) {
                std::vector<unsigned char> bytes((size_t)element.cbSize.QuadPart + 1);
                ULONG got = 0;
                stream->Read(bytes.data(), (ULONG)element.cbSize.QuadPart, &got);
                h = hash_bytes(bytes.data(), got);
                stream->Release();
            }
            printf("%*s%ls %llu %08x\n", depth * 2, "", element.pwcsName, element.cbSize.QuadPart, h);
        } else if (element.type == STGTY_STORAGE) {
            printf("%*s%ls/\n", depth * 2, "", element.pwcsName);
            IStorage *child;
            if (SUCCEEDED(storage->OpenStorage(element.pwcsName, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &child))) {
                show(child, depth + 1);
                child->Release();
            }
        }
        CoTaskMemFree(element.pwcsName);
    }
    elements->Release();
}

static void show_file(const char *tag, const wchar_t *name) {
    IStorage *storage;
    HRESULT hr = StgOpenStorage(name, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage);
    printf("%s %08lx\n", tag, hr);
    if (SUCCEEDED(hr)) { show(storage, 1); storage->Release(); }
}

// an ILockBytes of the program's own, in a vector
struct Bytes : ILockBytes {
    LONG refs = 1;
    std::vector<unsigned char> data;
    HRESULT STDMETHODCALLTYPE QueryInterface(REFIID iid, void **out) override {
        if (iid == IID_IUnknown || iid == IID_ILockBytes) { *out = this; AddRef(); return S_OK; }
        *out = nullptr;
        return E_NOINTERFACE;
    }
    ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
    ULONG STDMETHODCALLTYPE Release() override { return --refs; }
    HRESULT STDMETHODCALLTYPE ReadAt(ULARGE_INTEGER offset, void *buffer, ULONG count, ULONG *done) override {
        ULONG n = 0;
        if (offset.QuadPart < data.size()) {
            n = (ULONG)min((ULONGLONG)count, data.size() - offset.QuadPart);
            memcpy(buffer, data.data() + offset.QuadPart, n);
        }
        if (done) *done = n;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE WriteAt(ULARGE_INTEGER offset, const void *buffer, ULONG count, ULONG *done) override {
        if (offset.QuadPart + count > data.size()) data.resize((size_t)(offset.QuadPart + count));
        memcpy(data.data() + offset.QuadPart, buffer, count);
        if (done) *done = count;
        return S_OK;
    }
    HRESULT STDMETHODCALLTYPE Flush() override { return S_OK; }
    HRESULT STDMETHODCALLTYPE SetSize(ULARGE_INTEGER size) override { data.resize((size_t)size.QuadPart); return S_OK; }
    HRESULT STDMETHODCALLTYPE LockRegion(ULARGE_INTEGER, ULARGE_INTEGER, DWORD) override { return STG_E_INVALIDFUNCTION; }
    HRESULT STDMETHODCALLTYPE UnlockRegion(ULARGE_INTEGER, ULARGE_INTEGER, DWORD) override { return STG_E_INVALIDFUNCTION; }
    HRESULT STDMETHODCALLTYPE Stat(STATSTG *stat, DWORD) override {
        memset(stat, 0, sizeof *stat);
        stat->type = STGTY_LOCKBYTES;
        stat->cbSize.QuadPart = data.size();
        return S_OK;
    }
};

// a stream of text, and a storage's tree on one line: name/type/size, a storage's elements in braces
static void put_text(IStorage *storage, const wchar_t *name, const char *text) {
    IStream *stream;
    if (SUCCEEDED(storage->CreateStream(name, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &stream))) {
        stream->Write(text, (ULONG)strlen(text), nullptr);
        stream->Release();
    }
}

static void tree(IStorage *storage) {
    IEnumSTATSTG *elements;
    if (FAILED(storage->EnumElements(0, nullptr, 0, &elements))) return;
    STATSTG element;
    while (elements->Next(1, &element, nullptr) == S_OK) {
        printf(" %ls/%lu/%llu", element.pwcsName, element.type, element.cbSize.QuadPart);
        IStorage *child;
        if (element.type == STGTY_STORAGE &&
            SUCCEEDED(storage->OpenStorage(element.pwcsName, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &child))) {
            printf(" {");
            tree(child);
            printf(" }");
            child->Release();
        }
        CoTaskMemFree(element.pwcsName);
    }
    elements->Release();
}

static IStorage *temporary() {
    IStorage *storage = nullptr;
    StgCreateDocfile(nullptr, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE | STGM_DELETEONRELEASE, 0, &storage);
    return storage;
}

static bool signature(const unsigned char *bytes, size_t count) {
    static const unsigned char magic[8] = {0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1};
    return count >= 512 && memcmp(bytes, magic, 8) == 0;
}

int main(int argc, char **argv) {
    CoInitialize(nullptr);
    if (argc == 3 && strcmp(argv[1], "make") == 0) {
        wchar_t name[MAX_PATH];
        MultiByteToWideChar(CP_ACP, 0, argv[2], -1, name, MAX_PATH);
        IStorage *storage;
        HRESULT hr = StgCreateDocfile(name, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
        if (FAILED(hr)) { printf("MAKE %08lx\n", hr); return 1; }
        fill(storage, true);
        write_stream(storage, L"From Windows", 300, 9);
        storage->Release();
        return 0;
    }
    if (argc == 3 && strcmp(argv[1], "show") == 0) {
        wchar_t name[MAX_PATH];
        MultiByteToWideChar(CP_ACP, 0, argv[2], -1, name, MAX_PATH);
        show_file("SHOW", name);
        return 0;
    }
    IStorage *storage;
    DeleteFileW(L"doc.stg");
    HRESULT hr = StgCreateDocfile(L"doc.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
    printf("CREATE %08lx\n", hr);
    if (FAILED(hr)) return 1;
    fill(storage, true);
    storage->Release();

    HANDLE plain = CreateFileW(L"plain.txt", GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS, 0, nullptr);
    DWORD written;
    WriteFile(plain, "not a compound file", 19, &written, nullptr);
    CloseHandle(plain);
    printf("IS-STORAGE %08lx %08lx %08lx\n", StgIsStorageFile(L"doc.stg"), StgIsStorageFile(L"plain.txt"),
           StgIsStorageFile(L"missing.stg"));
    IStorage *again = nullptr;
    printf("NO-CREATE %08lx %d\n", StgCreateDocfile(L"doc.stg", STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &again), again == nullptr);
    IStorage *other = nullptr;
    printf("OPEN-PLAIN %08lx %d\n", StgOpenStorage(L"plain.txt", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &other), other == nullptr);
    printf("OPEN-MISSING %08lx\n", StgOpenStorage(L"missing.stg", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &other));
    show_file("WRITTEN", L"doc.stg");
    {
        CLSID read;
        IStorage *s;
        StgOpenStorage(L"doc.stg", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &s);
        printf("CLASS %d\n", SUCCEEDED(ReadClassStg(s, &read)) && IsEqualCLSID(read, test_class));
        s->Release();
    }

    // changed in direct mode, released: written
    if (SUCCEEDED(StgOpenStorage(L"doc.stg", nullptr, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage))) {
        printf("DESTROY %08lx\n", storage->DestroyElement(L"S07"));
        printf("RENAME %08lx\n", storage->RenameElement(L"S08", L"Renamed"));
        IStream *stream;
        if (SUCCEEDED(storage->OpenStream(L"Small", nullptr, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &stream))) {
            LARGE_INTEGER end;
            end.QuadPart = 0;
            stream->Seek(end, STREAM_SEEK_END, nullptr);
            stream->Write(" again", 6, nullptr);
            stream->Release();
        }
        IStorage *later;
        if (SUCCEEDED(storage->CreateStorage(L"Later", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &later))) {
            write_stream(later, L"Grown", 4500, 2);
            later->Release();
        }
        storage->Release();
    }
    show_file("CHANGED", L"doc.stg");

    // transacted: Revert, Commit, then a change released without one
    if (SUCCEEDED(StgOpenStorage(L"doc.stg", nullptr, STGM_READWRITE | STGM_TRANSACTED | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage))) {
        storage->DestroyElement(L"Large");
        printf("REVERT %08lx\n", storage->Revert());
        write_stream(storage, L"Kept", 10, 4);
        printf("COMMIT %08lx\n", storage->Commit(STGC_DEFAULT));
        storage->DestroyElement(L"Small");
        storage->Release();
    }
    show_file("TRANSACTED", L"doc.stg");

    // on an ILockBytes on an HGLOBAL
    ILockBytes *bytes;
    CreateILockBytesOnHGlobal(nullptr, TRUE, &bytes);
    hr = StgCreateDocfileOnILockBytes(bytes, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
    printf("ON-HGLOBAL %08lx\n", hr);
    fill(storage, false);
    printf("COMMIT %08lx\n", storage->Commit(STGC_DEFAULT));
    HGLOBAL global;
    GetHGlobalFromILockBytes(bytes, &global);
    {
        STATSTG stat;
        bytes->Stat(&stat, STATFLAG_NONAME);
        size_t size = (size_t)stat.cbSize.QuadPart;
        unsigned char *data = (unsigned char *)GlobalLock(global);
        printf("HGLOBAL signature %d %d\n", signature(data, size), StgIsStorageILockBytes(bytes) == S_OK);
        HGLOBAL copy = GlobalAlloc(GMEM_MOVEABLE, size);
        memcpy(GlobalLock(copy), data, size);
        GlobalUnlock(copy);
        GlobalUnlock(global);
        storage->Release();
        ILockBytes *copied;
        CreateILockBytesOnHGlobal(copy, TRUE, &copied);
        IStorage *opened;
        hr = StgOpenStorageOnILockBytes(copied, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &opened);
        printf("OPEN-HGLOBAL %08lx\n", hr);
        if (SUCCEEDED(hr)) { show(opened, 1); opened->Release(); }
        copied->Release();
    }
    bytes->Release();

    // on the program's own ILockBytes, written as the storage is released
    Bytes own;
    hr = StgCreateDocfileOnILockBytes(&own, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
    printf("ON-OWN %08lx\n", hr);
    fill(storage, false);
    storage->Release();
    printf("OWN signature %d refs %ld\n", signature(own.data.data(), own.data.size()), own.refs);
    Bytes empty;
    printf("OPEN-EMPTY %08lx\n", StgOpenStorageOnILockBytes(&empty, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage));
    hr = StgOpenStorageOnILockBytes(&own, nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage);
    printf("OPEN-OWN %08lx\n", hr);
    if (SUCCEEDED(hr)) { show(storage, 1); storage->Release(); }
    printf("OWN refs %ld\n", own.refs);

    // opened to read: changes refused
    if (SUCCEEDED(StgOpenStorage(L"doc.stg", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage))) {
        IStream *stream = nullptr;
        printf("READ-ONLY create %08lx destroy %08lx rename %08lx",
               storage->CreateStream(L"New", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &stream),
               storage->DestroyElement(L"Small"), storage->RenameElement(L"Small", L"Smaller"));
        if (SUCCEEDED(storage->OpenStream(L"Small", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream))) {
            ULONG done = 0;
            printf(" write %08lx", stream->Write("x", 1, &done));
            stream->Release();
        }
        printf("\n");
        storage->Release();
    }
    show_file("UNCHANGED", L"doc.stg");

    // StgCreateStorageEx and StgOpenStorageEx, as docfiles, and STGM_DELETEONRELEASE
    hr = StgCreateStorageEx(L"ex.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, STGFMT_DOCFILE, 0, nullptr,
                            nullptr, IID_IStorage, (void **)&storage);
    printf("CREATE-EX %08lx\n", hr);
    if (SUCCEEDED(hr)) { fill(storage, false); storage->Release(); }
    hr = StgOpenStorageEx(L"ex.stg", STGM_READ | STGM_SHARE_EXCLUSIVE, STGFMT_ANY, 0, nullptr, nullptr, IID_IStorage,
                          (void **)&storage);
    printf("OPEN-EX %08lx\n", hr);
    if (SUCCEEDED(hr)) { show(storage, 1); storage->Release(); }
    hr = StgCreateDocfile(L"gone.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE | STGM_DELETEONRELEASE, 0, &storage);
    printf("DELETE-ON-RELEASE %08lx", hr);
    if (SUCCEEDED(hr)) {
        fill(storage, false);
        printf(" there %d", GetFileAttributesW(L"gone.stg") != INVALID_FILE_ATTRIBUTES);
        storage->Release();
        printf(" after %d", GetFileAttributesW(L"gone.stg") != INVALID_FILE_ATTRIBUTES);
    }
    printf("\n");
    DeleteFileW(L"ex.stg");

    // a temporary docfile: a file of a new name in the directory for temporary files, kept unless DELETEONRELEASE
    hr = StgCreateDocfile(nullptr, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
    if (SUCCEEDED(hr)) {
        STATSTG stat;
        storage->Stat(&stat, STATFLAG_DEFAULT);
        wchar_t temp[MAX_PATH], name[MAX_PATH];
        GetTempPathW(MAX_PATH, temp);
        wcscpy(name, stat.pwcsName ? stat.pwcsName : L"");
        size_t length = wcslen(name), prefix = wcslen(temp);
        bool shaped = length == prefix + 23 && _wcsnicmp(name, temp, prefix) == 0 && wcsncmp(name + prefix, L"~DF", 3) == 0
                      && _wcsicmp(name + length - 4, L".TMP") == 0;
        printf("TEMP %08lx named %d mode %lx there %d", hr, shaped, stat.grfMode, GetFileAttributesW(name) != INVALID_FILE_ATTRIBUTES);
        CoTaskMemFree(stat.pwcsName);
        storage->Release();
        printf(" kept %d", GetFileAttributesW(name) != INVALID_FILE_ATTRIBUTES);
        DeleteFileW(name);
        if (SUCCEEDED(StgCreateDocfile(nullptr, STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE | STGM_DELETEONRELEASE, 0, &storage))) {
            storage->Stat(&stat, STATFLAG_DEFAULT);
            wcscpy(name, stat.pwcsName);
            CoTaskMemFree(stat.pwcsName);
            storage->Release();
            printf(" deleted %d", GetFileAttributesW(name) == INVALID_FILE_ATTRIBUTES);
        }
        printf("\n");
    }

    // element times: a storage's creation and modification times are kept, a stream has none; SNB exclusions
    if (SUCCEEDED(StgCreateDocfile(L"times.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage))) {
        IStorage *sub;
        if (SUCCEEDED(storage->CreateStorage(L"Sub", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &sub))) sub->Release();
        if (SUCCEEDED(storage->CreateStorage(L"Fresh", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &sub))) sub->Release();
        write_stream(storage, L"Str", 2, 1);
        FILETIME c = {0x11111111, 0x01d00000}, a = {0x33333333, 0x01d00002}, m = {0x22222222, 0x01d00001};
        printf("TIMES sub %08lx stream %08lx missing %08lx root %08lx\n", storage->SetElementTimes(L"Sub", &c, &a, &m),
               storage->SetElementTimes(L"Str", &c, &a, &m), storage->SetElementTimes(L"Nope", &c, &a, &m),
               storage->SetElementTimes(nullptr, &c, &a, &m));
        storage->Release();
    }
    for (int pass = 0; pass < 2; pass++) {
        wchar_t excluded[] = L"Str";
        wchar_t *snb[] = {excluded, nullptr};
        if (FAILED(StgOpenStorage(L"times.stg", nullptr, (pass ? STGM_READ : STGM_READWRITE) | STGM_SHARE_EXCLUSIVE,
                                  pass ? nullptr : snb, 0, &storage)))
            continue;
        IEnumSTATSTG *elements;
        storage->EnumElements(0, nullptr, 0, &elements);
        STATSTG element;
        printf("%s", pass ? "REOPENED" : "EXCLUDED");
        while (elements->Next(1, &element, nullptr) == S_OK) {
            if (wcscmp(element.pwcsName, L"Fresh") == 0)
                printf(" Fresh made %d", element.ctime.dwHighDateTime != 0 && element.mtime.dwHighDateTime != 0);
            else
                printf(" %ls %llu %08lx%08lx %08lx%08lx %08lx%08lx", element.pwcsName, element.cbSize.QuadPart,
                       element.ctime.dwHighDateTime, element.ctime.dwLowDateTime, element.atime.dwHighDateTime,
                       element.atime.dwLowDateTime, element.mtime.dwHighDateTime, element.mtime.dwLowDateTime);
            CoTaskMemFree(element.pwcsName);
        }
        printf("\n");
        elements->Release();
        storage->Release();
    }
    DeleteFileW(L"times.stg");

    // CopyTo: a storage of the same name merged into, streams replaced; IID_IStream excludes streams at every depth,
    // IID_IStorage the storages, an SNB names at the top, another IID nothing
    {
        static const struct { const char *label; int count; const IID *iid; bool snb; } copies[] = {
            {"ALL", 0, nullptr, false}, {"NO-STREAMS", 1, &IID_IStream, false}, {"NO-STORAGES", 1, &IID_IStorage, false},
            {"SNB", 0, nullptr, true}, {"OTHER-IID", 1, &IID_IUnknown, false}};
        for (auto &copy : copies) {
            IStorage *source = temporary(), *target = temporary(), *sub;
            put_text(source, L"A", "aaa");
            put_text(source, L"B", "bb");
            if (SUCCEEDED(source->CreateStorage(L"Sub", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &sub))) {
                put_text(sub, L"Y", "yyyy");
                put_text(sub, L"A", "inner");
                sub->Release();
            }
            put_text(target, L"B", "old");
            if (SUCCEEDED(target->CreateStorage(L"Sub", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &sub))) {
                put_text(sub, L"X", "x");
                sub->Release();
            }
            wchar_t a[] = L"A";
            wchar_t *snb[] = {a, nullptr};
            hr = source->CopyTo(copy.count, copy.iid, copy.snb ? snb : nullptr, target);
            printf("COPY-%s %08lx", copy.label, hr);
            tree(target);
            printf("\n");
            source->Release();
            target->Release();
        }
    }

    // a priority open reads, shares with everyone, and is refused to write; StgOpenStorage opens its file again
    if (SUCCEEDED(StgCreateDocfile(L"prio.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage))) {
        IStorage *sub;
        put_text(storage, L"A", "aaa");
        if (SUCCEEDED(storage->CreateStorage(L"Sub", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, 0, &sub))) sub->Release();
        storage->Release();
        IStorage *priority = nullptr;
        hr = StgOpenStorage(L"prio.stg", nullptr, STGM_PRIORITY | STGM_DIRECT | STGM_READ, nullptr, 0, &priority);
        printf("PRIORITY %08lx", hr);
        if (SUCCEEDED(hr)) {
            STATSTG stat;
            priority->Stat(&stat, STATFLAG_NONAME);
            printf(" mode %lx", stat.grfMode);
            IStream *stream = nullptr;
            hr = priority->OpenStream(L"A", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, 0, &stream);
            printf(" stream %08lx", hr);
            if (stream) stream->Release();
            IStorage *child = nullptr;
            hr = priority->OpenStorage(L"Sub", nullptr, STGM_READ | STGM_SHARE_EXCLUSIVE, nullptr, 0, &child);
            printf(" storage %08lx", hr);
            if (child) child->Release();
            IStorage *again = nullptr;
            hr = StgOpenStorage(nullptr, priority, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, nullptr, 0, &again);
            printf(" again %08lx", hr);
            if (again) {
                again->Stat(&stat, STATFLAG_NONAME);
                printf(" mode %lx", stat.grfMode);
                tree(again);
                again->Release();
            }
        }
        printf("\n");
        IStorage *refused = nullptr;
        hr = StgOpenStorage(L"prio.stg", nullptr, STGM_PRIORITY | STGM_DIRECT | STGM_READWRITE, nullptr, 0, &refused);
        printf("PRIORITY-WRITE %08lx\n", hr);
        if (refused) refused->Release();
        DeleteFileW(L"prio.stg");
    }

    // the formats other than docfiles (as on a FAT volume, which DJOS's volumes are): native, a file's property
    // sets, any; property sets of a docfile through StgCreateStorageEx
    {
        HANDLE file = CreateFileW(L"plain.txt", GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS, 0, nullptr);
        DWORD written;
        WriteFile(file, "hello", 5, &written, nullptr);
        CloseHandle(file);
        static const struct { const char *label; STGFMT format; const IID *iid; } formats[] = {
            {"NATIVE", STGFMT_NATIVE, &IID_IStorage}, {"FILE-STORAGE", STGFMT_FILE, &IID_IStorage},
            {"FILE-SETS", STGFMT_FILE, &IID_IPropertySetStorage}, {"ANY-STORAGE", STGFMT_ANY, &IID_IStorage},
            {"ANY-SETS", STGFMT_ANY, &IID_IPropertySetStorage}, {"DOCFILE-SETS", STGFMT_DOCFILE, &IID_IPropertySetStorage},
            {"STORAGE-SETS", STGFMT_STORAGE, &IID_IPropertySetStorage}};
        for (auto &format : formats) {
            void *object = nullptr;
            HRESULT made = StgCreateStorageEx(L"format.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, format.format, 0,
                                              nullptr, nullptr, *format.iid, &object);
            if (object) ((IUnknown *)object)->Release();
            object = nullptr;
            HRESULT opened = StgOpenStorageEx(L"format.stg", STGM_READ | STGM_SHARE_EXCLUSIVE, format.format, 0, nullptr, nullptr,
                                              *format.iid, &object);
            if (object) ((IUnknown *)object)->Release();
            object = nullptr;
            HRESULT plain = StgOpenStorageEx(L"plain.txt", STGM_READ | STGM_SHARE_EXCLUSIVE, format.format, 0, nullptr, nullptr,
                                             *format.iid, &object);
            if (object) ((IUnknown *)object)->Release();
            printf("FORMAT-%s %08lx %08lx %08lx\n", format.label, made, opened, plain);
            DeleteFileW(L"format.stg");
        }
        DeleteFileW(L"plain.txt");
    }

    // a file's root storage reports the file's times
    if (SUCCEEDED(StgCreateDocfile(L"root.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage))) {
        STATSTG stat;
        storage->Stat(&stat, STATFLAG_NONAME);
        HANDLE file = CreateFileW(L"root.stg", 0, FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr, OPEN_EXISTING, 0, nullptr);
        FILETIME created, accessed, written;
        GetFileTime(file, &created, &accessed, &written);
        CloseHandle(file);
        printf("ROOT-TIMES %d %d %d %d\n", CompareFileTime(&stat.ctime, &created) == 0, CompareFileTime(&stat.mtime, &written) == 0,
               CompareFileTime(&stat.atime, &accessed) == 0, stat.mtime.dwHighDateTime != 0);
        storage->Release();
        DeleteFileW(L"root.stg");
    }

    // a file root's SetElementTimes sets the file's write time at once (and a release that changes nothing keeps
    // it); SetFileTime the same of a file (times FAT32 holds exactly: even seconds)
    {
        FILETIME first = {0x16006000, 0x01D710B4}, second = {0x8754B200, 0x01D892AA};
        auto file_written = [](const wchar_t *name) {
            HANDLE file = CreateFileW(name, GENERIC_READ, FILE_SHARE_READ, nullptr, OPEN_EXISTING, 0, nullptr);
            FILETIME created, accessed, written = {};
            GetFileTime(file, &created, &accessed, &written);
            CloseHandle(file);
            return written;
        };
        IStorage *storage = nullptr;
        StgCreateDocfile(L"times.stg", STGM_CREATE | STGM_READWRITE | STGM_SHARE_EXCLUSIVE, 0, &storage);
        put_text(storage, L"S", "abc");
        HRESULT set = storage->SetElementTimes(nullptr, nullptr, nullptr, &first);
        STATSTG stat;
        storage->Stat(&stat, STATFLAG_NONAME);
        int stat_first = CompareFileTime(&stat.mtime, &first) == 0;
        storage->Release();
        FILETIME written = file_written(L"times.stg");
        printf("ROOT-SETTIMES %08lx stat %d file %d", set, stat_first, CompareFileTime(&written, &first) == 0);
        StgOpenStorage(L"times.stg", nullptr, STGM_READWRITE | STGM_SHARE_EXCLUSIVE, nullptr, 0, &storage);
        storage->Stat(&stat, STATFLAG_NONAME);
        printf(" reopened %d", CompareFileTime(&stat.mtime, &first) == 0);
        set = storage->SetElementTimes(nullptr, nullptr, nullptr, &second);
        storage->Release();
        written = file_written(L"times.stg");
        printf(" again %08lx %d", set, CompareFileTime(&written, &second) == 0);
        StgOpenStorage(L"times.stg", nullptr, STGM_READ | STGM_SHARE_DENY_WRITE, nullptr, 0, &storage);
        set = storage->SetElementTimes(nullptr, nullptr, nullptr, &first);
        storage->Release();
        written = file_written(L"times.stg");
        printf(" read-only %08lx %d\n", set, CompareFileTime(&written, &second) == 0);
        DeleteFileW(L"times.stg");
        HANDLE file = CreateFileW(L"times.txt", GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS, 0, nullptr);
        DWORD done = 0;
        WriteFile(file, "abc", 3, &done, nullptr);
        BOOL ok = SetFileTime(file, nullptr, nullptr, &first);
        CloseHandle(file);
        written = file_written(L"times.txt");
        printf("FILE-TIME %d %d\n", ok != 0, CompareFileTime(&written, &first) == 0);
        DeleteFileW(L"times.txt");
    }

    show_file("WINDOWS", L"windows.stg");
    DeleteFileW(L"doc.stg");
    DeleteFileW(L"plain.txt");
    printf("END\n");
    CoUninitialize();
    return 0;
}
