// Drives clip.exe on Windows (DJOS D164) as programs/win32-clipboard-test.lisp does on DJOS, for the lines the
// CLC-QEMU test win32-clipboard expects: starts "clip target", then "clip source", their output on this one's;
// drags from the source onto the target with the mouse; C to the target; Q to the source and, once it has ended,
// the clipboard's "DJOS Fruit"; Q to the target.  It changes this machine's clipboard.  build.bat makes
// clipdrive.exe (not used by the test).
#include <windows.h>
#include <stdio.h>

static PROCESS_INFORMATION start(const wchar_t *arguments) {
    wchar_t line[MAX_PATH + 32];
    GetModuleFileNameW(nullptr, line, MAX_PATH);
    wchar_t *slash = wcsrchr(line, L'\\');
    swprintf(slash + 1, 40, L"clip.exe %s", arguments);
    STARTUPINFOW s = {sizeof s};
    s.dwFlags = STARTF_USESTDHANDLES;
    s.hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE);
    s.hStdError = GetStdHandle(STD_ERROR_HANDLE);
    s.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
    PROCESS_INFORMATION p = {};
    CreateProcessW(nullptr, line, nullptr, nullptr, TRUE, 0, nullptr, nullptr, &s, &p);
    return p;
}

static HWND wait_for(const wchar_t *name) {
    for (int k = 0; k < 100; k++) {
        HWND w = FindWindowW(name, nullptr);
        if (w) return w;
        Sleep(50);
    }
    return nullptr;
}

static void center(HWND w, int *x, int *y) {
    RECT r;
    GetWindowRect(w, &r);
    *x = (r.left + r.right) / 2;
    *y = (r.top + r.bottom) / 2;
}

int main() {
    PROCESS_INFORMATION target = start(L"target");
    HWND t = wait_for(L"ClipTarget");
    Sleep(1000);
    PROCESS_INFORMATION source = start(L"source");
    HWND s = wait_for(L"ClipSource");
    Sleep(1500);
    int sx, sy, tx, ty;
    center(s, &sx, &sy);
    center(t, &tx, &ty);
    SetForegroundWindow(s);
    SetCursorPos(sx, sy);
    Sleep(200);
    mouse_event(MOUSEEVENTF_LEFTDOWN, 0, 0, 0, 0);
    Sleep(300);
    for (int k = 1; k <= 20; k++) {
        SetCursorPos(sx + (tx - sx) * k / 20, sy + (ty - sy) * k / 20);
        mouse_event(MOUSEEVENTF_MOVE, 0, 0, 0, 0);
        Sleep(50);
    }
    Sleep(300);
    mouse_event(MOUSEEVENTF_LEFTUP, 0, 0, 0, 0);
    Sleep(1000);
    PostMessageW(t, WM_KEYDOWN, 'C', 0);
    Sleep(1000);
    PostMessageW(s, WM_KEYDOWN, 'Q', 0);
    WaitForSingleObject(source.hProcess, 10000);
    Sleep(300);
    UINT fruit = RegisterClipboardFormatW(L"DJOS Fruit");
    if (OpenClipboard(nullptr)) {
        HANDLE h = GetClipboardData(fruit);
        printf("DRIVE-FRUIT %ls\n", h ? (const wchar_t *)GlobalLock(h) : L"(none)");
        fflush(stdout);
        if (h) GlobalUnlock(h);
        CloseClipboard();
    }
    PostMessageW(t, WM_KEYDOWN, 'Q', 0);
    WaitForSingleObject(target.hProcess, 10000);
    return 0;
}
