// Compound files (DJOS D166): structured storage written to files and ILockBytes and read back.
// "storage make FILE" writes the fixture a run reads (made by Windows: clc-tests/win32/windows.stg); "storage show
// FILE" prints a compound file's tree; "storage" runs the test: a docfile made, closed without a Commit (direct
// mode writes through), checked by StgIsStorageFile, refused without STGM_CREATE, opened and printed, changed and
// printed, transacted (Revert, Commit, a release without one), on an ILockBytes on an HGLOBAL and on the program's
// own ILockBytes, then the fixture Windows wrote.
#include <windows.h>
#include <ole2.h>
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

    show_file("WINDOWS", L"windows.stg");
    DeleteFileW(L"doc.stg");
    DeleteFileW(L"plain.txt");
    printf("END\n");
    CoUninitialize();
    return 0;
}
