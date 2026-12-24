/* cliptext.c: the clipboard's text formats made from each other, as bytes.  Windows converts CF_TEXT with the system's
   code page, not the program's; DJOS's system code page is UTF-8, so its lines differ from a Western Windows'.

   cl:   cl /nologo /W4 /O2 /MT cliptext.c /link user32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <string.h>

static void put(UINT format, const void *bytes, size_t n)
{
    HGLOBAL g = GlobalAlloc(GMEM_MOVEABLE, n);
    void *p = g ? GlobalLock(g) : NULL;
    if (!p) return;
    memcpy(p, bytes, n);
    GlobalUnlock(g);
    SetClipboardData(format, g);
}

static void show(const char *what, UINT format)
{
    HGLOBAL g = GetClipboardData(format);
    const unsigned char *p = g ? GlobalLock(g) : NULL;
    int unit = format == CF_UNICODETEXT ? 2 : 1, i;
    printf("%s", what);
    if (!p) { puts(" none"); return; }
    for (i = 0; p[i] || (unit == 2 && p[i + 1]); i += unit)
        if (unit == 2) printf(" %04x", p[i] | p[i + 1] << 8); else printf(" %02x", p[i]);
    puts("");
    GlobalUnlock(g);
}

int main(void)
{
    HWND h = CreateWindowExW(0, L"STATIC", L"", WS_POPUP, 0, 0, 1, 1, NULL, NULL, GetModuleHandleW(NULL), NULL);
    OpenClipboard(h); EmptyClipboard(); put(CF_UNICODETEXT, L"\xE9\x4E2D\xD83D\xDE00!", 12); CloseClipboard();
    OpenClipboard(h); show("TEXT", CF_TEXT); show("OEM", CF_OEMTEXT);
    EmptyClipboard(); put(CF_TEXT, "\xC3\xA9\xE4\xB8\xAD!", 7); CloseClipboard();
    OpenClipboard(h); show("UNICODE", CF_UNICODETEXT); show("OEM", CF_OEMTEXT);
    EmptyClipboard(); CloseClipboard();
    puts("CLIPTEXT-END");
    return 0;
}
