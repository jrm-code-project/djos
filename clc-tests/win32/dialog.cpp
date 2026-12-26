// A Windows program whose user interface is modal: a dialog from its resources (dialog.rc), a message box and
// a dialog from a template in memory.  DJOS's CLC-QEMU test win32-dialogs (clc/clc-programs-win32-controls.lisp) runs
// it, clicks and types at it, and checks what it prints.  build.bat makes dialog.exe.
#include <windows.h>
#include <commctrl.h>
#include <stdio.h>
#include <vector>
#include "dialog.h"

static void say(const char *format, ...) {
    char line[512];
    va_list arguments;
    va_start(arguments, format);
    int n = vsnprintf(line, sizeof line, format, arguments);
    va_end(arguments);
    DWORD written;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), line, n, &written, nullptr);
}

static INT_PTR CALLBACK form(HWND dialog, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_INITDIALOG:
        SetDlgItemTextW(dialog, IDC_NAME, L"Lisp");
        SetDlgItemInt(dialog, IDC_COUNT, (UINT)lparam * 6, FALSE);
        CheckRadioButton(dialog, IDC_RED, IDC_BLUE, IDC_BLUE);
        say("INIT %d %d\n", GetDlgCtrlID(GetDlgItem(dialog, IDC_COUNT)), IsDlgButtonChecked(dialog, IDC_BLUE));
        return TRUE;
    case WM_COMMAND:
        switch (LOWORD(wparam)) {
        case IDC_CHECK:
            if (HIWORD(wparam) == BN_CLICKED) say("CHECK %d\n", IsDlgButtonChecked(dialog, IDC_CHECK));
            return TRUE;
        case IDOK: {
            wchar_t name[64];
            char narrow[64];
            BOOL translated;
            GetDlgItemTextW(dialog, IDC_NAME, name, 64);
            GetDlgItemTextA(dialog, IDC_NAME, narrow, 5);
            UINT count = GetDlgItemInt(dialog, IDC_COUNT, &translated, FALSE);
            say("FORM %ls %s %u %d %d %d %d\n", name, narrow, count, translated, IsDlgButtonChecked(dialog, IDC_CHECK),
                IsDlgButtonChecked(dialog, IDC_RED), IsDlgButtonChecked(dialog, IDC_BLUE));
            EndDialog(dialog, 42);
            return TRUE;
        }
        case IDCANCEL:
            EndDialog(dialog, 2);
            return TRUE;
        }
        break;
    }
    return FALSE;
}

static INT_PTR CALLBACK brief(HWND dialog, UINT message, WPARAM wparam, LPARAM lparam) {
    if (message == WM_INITDIALOG) {
        wchar_t title[32];
        GetWindowTextW(dialog, title, 32);
        say("SMALL %ls %d\n", title, (int)lparam);
        return TRUE;
    }
    if (message == WM_COMMAND && LOWORD(wparam) == IDOK) {
        EndDialog(dialog, 5);
        return TRUE;
    }
    return FALSE;
}

// A DLGTEMPLATE with a static text and a default push button, built word by word.
static std::vector<WORD> small_template() {
    std::vector<WORD> t;
    auto dword = [&](DWORD d) { t.push_back(LOWORD(d)); t.push_back(HIWORD(d)); };
    auto text = [&](const wchar_t *s) { do t.push_back(*s); while (*s++); };
    auto align = [&]() { if (t.size() % 2) t.push_back(0); };
    dword(WS_POPUP | WS_CAPTION | WS_SYSMENU | DS_MODALFRAME);
    dword(0);
    t.push_back(2);                                     // items
    t.push_back(0); t.push_back(0); t.push_back(120); t.push_back(50);
    t.push_back(0); t.push_back(0);                     // no menu, the dialog class
    text(L"Small one");
    align();
    dword(WS_CHILD | WS_VISIBLE | SS_LEFT); dword(0);
    t.push_back(8); t.push_back(8); t.push_back(100); t.push_back(10);
    t.push_back((WORD)-1); t.push_back(0xFFFF); t.push_back(0x0082);
    text(L"Press Enter");
    t.push_back(0);
    align();
    dword(WS_CHILD | WS_VISIBLE | WS_TABSTOP | BS_DEFPUSHBUTTON); dword(0);
    t.push_back(35); t.push_back(28); t.push_back(50); t.push_back(14);
    t.push_back(IDOK); t.push_back(0xFFFF); t.push_back(0x0080);
    text(L"Go");
    t.push_back(0);
    return t;
}

static INT_PTR CALLBACK more(HWND dialog, UINT message, WPARAM wparam, LPARAM lparam) {
    switch (message) {
    case WM_INITDIALOG: {
        for (const wchar_t *fruit : {L"Cherry", L"Apple", L"Banana"}) SendDlgItemMessageW(dialog, IDC_LIST, LB_ADDSTRING, 0, (LPARAM)fruit);
        SendDlgItemMessageW(dialog, IDC_LIST, LB_INSERTSTRING, 1, (LPARAM)L"Apricot");
        SendDlgItemMessageW(dialog, IDC_LIST, LB_SETITEMDATA, 2, 77);
        SendDlgItemMessageW(dialog, IDC_LIST, LB_SETCURSEL, 0, 0);
        for (const char *size : {"Small", "Medium", "Large"}) SendDlgItemMessageA(dialog, IDC_COMBO, CB_ADDSTRING, 0, (LPARAM)size);
        SendDlgItemMessageW(dialog, IDC_COMBO, CB_SETCURSEL, 1, 0);
        SetDlgItemTextW(dialog, IDC_NOTES, L"first line");
        SendDlgItemMessageW(dialog, IDC_PROGRESS, PBM_SETRANGE, 0, MAKELPARAM(0, 100));
        SendDlgItemMessageW(dialog, IDC_PROGRESS, PBM_SETPOS, 30, 0);
        SendDlgItemMessageW(dialog, IDC_TRACK, TBM_SETRANGE, TRUE, MAKELPARAM(0, 10));
        SendDlgItemMessageW(dialog, IDC_TRACK, TBM_SETPOS, TRUE, 4);
        SendDlgItemMessageW(dialog, IDC_SPIN, UDM_SETRANGE32, 0, 20);
        SendDlgItemMessageW(dialog, IDC_SPIN, UDM_SETPOS32, 0, 5);
        wchar_t text[32];
        SendDlgItemMessageW(dialog, IDC_LIST, LB_GETTEXT, 1, (LPARAM)text);
        say("MORE INIT %d %ls %d %d %d\n", (int)SendDlgItemMessageW(dialog, IDC_LIST, LB_GETCOUNT, 0, 0), text,
            (int)SendDlgItemMessageW(dialog, IDC_LIST, LB_FINDSTRINGEXACT, -1, (LPARAM)L"banana"),
            (int)SendDlgItemMessageW(dialog, IDC_COMBO, CB_GETCURSEL, 0, 0), GetDlgItemInt(dialog, IDC_QTY, nullptr, FALSE));
        return TRUE;
    }
    case WM_COMMAND:
        switch (LOWORD(wparam)) {
        case IDC_LIST:
            if (HIWORD(wparam) == LBN_SELCHANGE) say("LIST %d\n", (int)SendDlgItemMessageW(dialog, IDC_LIST, LB_GETCURSEL, 0, 0));
            return TRUE;
        case IDC_COMBO:
            if (HIWORD(wparam) == CBN_SELCHANGE) say("COMBO %d\n", (int)SendDlgItemMessageW(dialog, IDC_COMBO, CB_GETCURSEL, 0, 0));
            if (HIWORD(wparam) == CBN_DROPDOWN) say("COMBO DOWN\n");
            return TRUE;
        case IDC_ASK: {
            int answer = MessageBoxW(dialog, L"Really?", L"More", MB_OKCANCEL);
            say("ASK %d %d\n", answer, IsWindowEnabled(dialog));
            return TRUE;
        }
        case IDOK: {
            wchar_t fruit[32], size[32], notes[128];
            int k = (int)SendDlgItemMessageW(dialog, IDC_LIST, LB_GETCURSEL, 0, 0);
            SendDlgItemMessageW(dialog, IDC_LIST, LB_GETTEXT, k, (LPARAM)fruit);
            GetDlgItemTextW(dialog, IDC_COMBO, size, 32);
            GetDlgItemTextW(dialog, IDC_NOTES, notes, 128);
            for (wchar_t *c = notes; *c; c++) if (*c == L'\r') *c = L'|'; else if (*c == L'\n') *c = L'/';
            SendDlgItemMessageW(dialog, IDC_PROGRESS, PBM_STEPIT, 0, 0);
            say("MORE %ls %d %ls %ls lines %d progress %d track %d qty %d spin %d\n", fruit,
                (int)SendDlgItemMessageW(dialog, IDC_LIST, LB_GETITEMDATA, k, 0), size, notes,
                (int)SendDlgItemMessageW(dialog, IDC_NOTES, EM_GETLINECOUNT, 0, 0),
                (int)SendDlgItemMessageW(dialog, IDC_PROGRESS, PBM_GETPOS, 0, 0),
                (int)SendDlgItemMessageW(dialog, IDC_TRACK, TBM_GETPOS, 0, 0), GetDlgItemInt(dialog, IDC_QTY, nullptr, FALSE),
                (int)SendDlgItemMessageW(dialog, IDC_SPIN, UDM_GETPOS32, 0, 0));
            EndDialog(dialog, 7);
            return TRUE;
        }
        case IDCANCEL:
            EndDialog(dialog, 2);
            return TRUE;
        }
        break;
    case WM_HSCROLL:
        if (LOWORD(wparam) == TB_ENDTRACK) say("TRACK %d\n", (int)SendDlgItemMessageW(dialog, IDC_TRACK, TBM_GETPOS, 0, 0));
        return TRUE;
    case WM_VSCROLL:
        if (LOWORD(wparam) == SB_THUMBPOSITION) say("SPIN %d\n", (int)(short)HIWORD(wparam));
        return TRUE;
    }
    return FALSE;
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE, PWSTR, int) {
    say("DIALOG START\n");
    INT_PTR result = DialogBoxParamW(instance, MAKEINTRESOURCEW(IDD_FORM), nullptr, form, 7);
    say("DIALOG RESULT %d\n", (int)result);
    int answer = MessageBoxW(nullptr, L"Save the changes to the form?", L"Dialog test", MB_YESNOCANCEL | MB_DEFBUTTON2);
    say("MESSAGEBOX %d\n", answer);
    answer = MessageBoxA(nullptr, "Nothing to save.", "Dialog test", MB_OK);
    say("MESSAGEBOX-A %d\n", answer);
    std::vector<WORD> t = small_template();
    result = DialogBoxIndirectParamW(instance, (LPCDLGTEMPLATEW)t.data(), nullptr, brief, 3);
    say("INDIRECT %d\n", (int)result);
    result = DialogBoxParamW(instance, MAKEINTRESOURCEW(999), nullptr, form, 0);
    DWORD error = GetLastError();
    say("MISSING %d %d\n", (int)result, (int)error);
    INITCOMMONCONTROLSEX classes = {sizeof classes, ICC_PROGRESS_CLASS | ICC_BAR_CLASSES | ICC_UPDOWN_CLASS};
    InitCommonControlsEx(&classes);
    result = DialogBoxParamW(instance, MAKEINTRESOURCEW(IDD_MORE), nullptr, more, 0);
    say("MORE RESULT %d\n", (int)result);
    return 0;
}
