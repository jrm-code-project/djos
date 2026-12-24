/* paints.c: when a window gets WM_PAINT, and for which part.  A top-level window keeps its pixels while others cover it,
   move or change, so only what is new is painted.  Prints one line for each step; DJOS must print what Windows 11 does.

   cl:   cl /nologo /W4 /O2 /MT paints.c /link user32.lib gdi32.lib */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>

static HWND a, b, c, d, whole, edit;
static struct { int n; RECT r; } seen[5];

static int slot(HWND h) { return h == a ? 0 : h == b ? 1 : h == c ? 2 : h == d ? 3 : 4; }

static LRESULT CALLBACK Proc(HWND h, UINT m, WPARAM w, LPARAM l)
{
    if (m == WM_PAINT) {
        PAINTSTRUCT ps;
        int k = slot(h);
        BeginPaint(h, &ps);
        if (seen[k].n++) UnionRect(&seen[k].r, &seen[k].r, &ps.rcPaint); else seen[k].r = ps.rcPaint;
        EndPaint(h, &ps);
        return 0;
    }
    return DefWindowProcW(h, m, w, l);
}

static void step(const char *what)
{
    static const char *names[] = { "a", "b", "c", "d", "whole" };
    MSG msg; int k, quiet = 0;
    while (quiet < 5) {
        if (PeekMessageW(&msg, NULL, 0, 0, PM_REMOVE)) { DispatchMessageW(&msg); quiet = 0; }
        else { Sleep(10); quiet++; }
    }
    printf("%s:", what);
    for (k = 0; k < 5; k++)
        if (seen[k].n)
            printf(" %s %ld,%ld-%ld,%ld", names[k], seen[k].r.left, seen[k].r.top, seen[k].r.right, seen[k].r.bottom);
    puts("");
    ZeroMemory(seen, sizeof seen);
}

static HWND make(const WCHAR *klass, DWORD style, int x, int y, int w, int h, HWND parent)
{
    return CreateWindowExW(0, klass, L"", style, x, y, w, h, parent, NULL, GetModuleHandleW(NULL), NULL);
}

int main(void)
{
    WNDCLASSW w; RECT r;
    setvbuf(stdout, NULL, _IONBF, 0);
    ZeroMemory(&w, sizeof w); w.lpfnWndProc = Proc; w.hInstance = GetModuleHandleW(NULL); w.lpszClassName = L"Paints";
    w.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1); RegisterClassW(&w);
    w.lpszClassName = L"PaintsWhole"; w.style = CS_HREDRAW | CS_VREDRAW; RegisterClassW(&w);
    a = make(L"Paints", WS_POPUP, 100, 100, 200, 160, NULL); step("hidden");
    ShowWindow(a, SW_SHOWNA); step("shown");
    b = make(L"Paints", WS_POPUP, 150, 130, 100, 80, NULL); ShowWindow(b, SW_SHOWNA); step("covered");
    EnableWindow(a, FALSE); step("disabled"); EnableWindow(a, TRUE); step("enabled");
    SetWindowTextW(a, L"title"); step("title");
    ShowWindow(a, SW_SHOWNA); step("shown again");
    MoveWindow(b, 170, 150, 100, 80, TRUE); step("cover moved");
    ShowWindow(b, SW_HIDE); step("uncovered"); ShowWindow(b, SW_SHOWNA); step("back");
    MoveWindow(a, 120, 110, 200, 160, TRUE); step("moved");
    MoveWindow(a, 120, 110, 220, 160, TRUE); step("wider");
    MoveWindow(a, 120, 110, 220, 180, TRUE); step("taller");
    MoveWindow(a, 120, 110, 200, 160, TRUE); step("smaller");
    MoveWindow(a, 120, 110, 200, 160, TRUE); step("same");
    SetWindowPos(a, NULL, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE); step("no change");
    whole = make(L"PaintsWhole", WS_POPUP, 330, 100, 100, 100, NULL); ShowWindow(whole, SW_SHOWNA); step("whole shown");
    MoveWindow(whole, 340, 100, 100, 100, TRUE); step("whole moved");
    MoveWindow(whole, 340, 100, 110, 100, TRUE); step("whole wider");

    puts("invalid");
    SetRect(&r, 10, 20, 30, 40); InvalidateRect(a, &r, TRUE); step("part");
    InvalidateRect(a, &r, TRUE); SetRect(&r, 50, 60, 70, 80); InvalidateRect(a, &r, FALSE); step("two parts");
    InvalidateRect(a, NULL, TRUE); step("all");
    SetRect(&r, 10, 20, 30, 40); RedrawWindow(a, &r, NULL, RDW_INVALIDATE | RDW_UPDATENOW); step("redraw");
    SetRect(&r, 190, 150, 900, 900); InvalidateRect(a, &r, TRUE); step("cut");
    UpdateWindow(a); step("nothing");

    puts("children");
    c = make(L"Paints", WS_CHILD, 20, 20, 60, 50, a); step("child hidden");
    ShowWindow(c, SW_SHOWNA); step("child shown");
    d = make(L"Paints", WS_CHILD | WS_VISIBLE, 120, 20, 40, 40, a); step("second");
    MoveWindow(c, 20, 90, 60, 50, TRUE); step("child moved");
    MoveWindow(c, 20, 90, 80, 50, TRUE); step("child wider");
    MoveWindow(c, 20, 90, 60, 50, TRUE); step("child narrower");
    EnableWindow(c, FALSE); step("child disabled");
    SetRect(&r, 0, 0, 10, 10); InvalidateRect(a, &r, TRUE); step("parent away");
    SetRect(&r, 30, 100, 40, 110); InvalidateRect(a, &r, TRUE); step("parent under");
    InvalidateRect(c, NULL, TRUE); step("child alone");
    MoveWindow(a, 130, 120, 200, 160, TRUE); step("parent moved");
    ShowWindow(c, SW_HIDE); step("child gone");
    DestroyWindow(d); d = NULL; step("child destroyed");
    edit = make(L"EDIT", WS_CHILD | WS_VISIBLE, 10, 10, 50, 20, a); step("edit made");
    SetWindowTextW(edit, L"text"); step("edit text");
    MoveWindow(edit, 10, 60, 50, 20, TRUE); step("edit moved");
    ShowWindow(edit, SW_HIDE); step("edit hidden"); ShowWindow(edit, SW_SHOWNA); step("edit shown");
    DestroyWindow(edit); step("edit destroyed");
    DestroyWindow(b); b = NULL; step("cover destroyed");

    puts("pixels");
    {
        HDC dc = GetDC(a); HBRUSH red = CreateSolidBrush(RGB(255, 0, 0));
        SetRect(&r, 0, 0, 200, 160); FillRect(dc, &r, red);
        b = make(L"Paints", WS_POPUP, 130, 120, 100, 80, NULL); ShowWindow(b, SW_SHOWNA); step("covered");
        SetRect(&r, 50, 50, 60, 60); FillRect(dc, &r, (HBRUSH)GetStockObject(BLACK_BRUSH));
        ShowWindow(b, SW_HIDE); step("uncovered");
        printf("kept %06lx %06lx\n", GetPixel(dc, 5, 5), GetPixel(dc, 55, 55));
        MoveWindow(a, 160, 140, 200, 160, TRUE); step("moved");
        printf("kept %06lx %06lx\n", GetPixel(dc, 5, 5), GetPixel(dc, 55, 55));
        DeleteObject(red); ReleaseDC(a, dc);
    }
    DestroyWindow(a); DestroyWindow(b);

    puts("clipping");
    a = make(L"Paints", WS_POPUP | WS_CLIPCHILDREN, 100, 100, 200, 160, NULL); ShowWindow(a, SW_SHOWNA); step("shown");
    c = make(L"Paints", WS_CHILD | WS_VISIBLE, 20, 20, 60, 50, a); step("child made");
    ShowWindow(c, SW_HIDE); step("child hidden"); ShowWindow(c, SW_SHOWNA); step("child shown");
    MoveWindow(c, 40, 40, 70, 50, TRUE); step("child moved");
    InvalidateRect(a, NULL, TRUE); step("parent alone");
    d = make(L"Paints", WS_CHILD | WS_VISIBLE, 180, 140, 60, 50, a); step("child cut");
    edit = make(L"EDIT", WS_CHILD | WS_VISIBLE, 10, 100, 50, 20, a); step("edit made");
    MoveWindow(edit, 70, 100, 50, 20, TRUE); step("edit moved");
    ShowWindow(edit, SW_HIDE); step("edit hidden"); ShowWindow(edit, SW_SHOWNA); step("edit shown");
    {
        PAINTSTRUCT ps; HDC dc;
        SetRect(&r, 5, 6, 15, 26); InvalidateRect(a, &r, FALSE);
        dc = BeginPaint(a, &ps); GetClipBox(dc, &r); EndPaint(a, &ps);
        printf("clip %ld,%ld-%ld,%ld\n", r.left, r.top, r.right, r.bottom);
        ValidateRect(a, NULL); step("validated");
    }
    DestroyWindow(a); DestroyWindow(whole);
    puts("PAINTS-END");
    return 0;
}
