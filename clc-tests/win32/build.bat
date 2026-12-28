@rem Builds the Win32 programs that DJOS's tests of D151 and D152 run (clc/clc-programs-win32.lisp), with Microsoft's C++
@rem compiler: NAME.exe has the C++ library inside, NAME-md.exe takes it from vcruntime140.dll and msvcp140.dll.
@rem Run it here, in a "x64 Native Tools" command prompt.
for %%f in (threads exceptions sockets network ending) do cl /nologo /EHs /std:c++20 /O2 /MT /Brepro %%f.cpp /Fe%%f.exe /link /Brepro synchronization.lib ws2_32.lib kernel32.lib
for %%f in (threads exceptions network) do cl /nologo /EHs /std:c++20 /O2 /MD /Brepro %%f.cpp /Fe%%f-md.exe /link /Brepro synchronization.lib ws2_32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro async.cpp /Feasync.exe /link /Brepro synchronization.lib ws2_32.lib kernel32.lib mswsock.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro tls.cpp /Fetls.exe /link /Brepro ws2_32.lib secur32.lib crypt32.lib
cl /nologo /EHa /std:c++20 /O2 /MT /Brepro /LD library.cpp /Felibrary.dll /link /Brepro kernel32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro /LD guilib.cpp /Feguilib.dll /link /Brepro /SUBSYSTEM:WINDOWS user32.lib gdi32.lib kernel32.lib
rc /nologo dialog.rc
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro dialog.cpp dialog.res /Fedialog.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib comctl32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro controls.cpp /Fecontrols.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro children.cpp /Fechildren.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro family.cpp /Fefamily.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro common.cpp /Fecommon.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib comctl32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro drawing.cpp /Fedrawing.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro fonts.cpp /Fefonts.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro views.cpp /Feviews.exe /link /Brepro /MANIFEST:EMBED /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib comctl32.lib
rc /nologo explorer.rc
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro explorer.cpp explorer.res /Feexplorer.exe /link /Brepro /MANIFEST:EMBED /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib comctl32.lib
rem shell.exe with /O1: Defender's machine learning took the /O2 build for a trojan (Bearfoos.A!ml, D163)
rc /nologo shell.rc
cl /nologo /EHs /std:c++20 /O1 /MT /Brepro shell.cpp shell.res /Feshell.exe /link /Brepro /MANIFEST:EMBED /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib comctl32.lib ole32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro clip.cpp /Feclip.exe /link /Brepro /SUBSYSTEM:WINDOWS user32.lib kernel32.lib gdi32.lib ole32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro storage.cpp /Festorage.exe /link /Brepro ole32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro properties.cpp /Feproperties.exe /link /Brepro ole32.lib oleaut32.lib
cl /nologo /EHs /std:c++20 /O2 /MT /Brepro clipdrive.cpp /Feclipdrive.exe /link /Brepro user32.lib kernel32.lib
cl /nologo /W4 /O2 /MT /Brepro avx.c
cl /nologo /W4 /O2 /MT /Brepro narrow.c /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro subclass.c /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro codepage.c /link /Brepro /MANIFEST:EMBED /MANIFESTINPUT:codepage.manifest user32.lib gdi32.lib
cl /nologo /W4 /O2 /MT /Brepro title.c /link /Brepro /MANIFEST:EMBED /MANIFESTINPUT:codepage.manifest user32.lib
cl /nologo /W4 /O2 /MT /Brepro cliptext.c /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro msgwait.c /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro queues.c /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro paints.c /link /Brepro user32.lib gdi32.lib
cl /nologo /W4 /O2 /MT /Brepro attach.c /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro raise.c /link /Brepro user32.lib gdi32.lib
cl /nologo /W4 /O2 /MT /Brepro owned.c /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro othertext.c /link /Brepro /MANIFEST:EMBED /MANIFESTINPUT:codepage.manifest user32.lib
rc /nologo keys.rc
cl /nologo /W4 /O2 /MT /Brepro keys.c keys.res /link /Brepro user32.lib
cl /nologo /W4 /O2 /MT /Brepro win_callback_test.c /link /Brepro /SUBSYSTEM:WINDOWS user32.lib gdi32.lib
rem the same program by the Tiny C Compiler 0.9.27 that the test tcc-program fetches
..\..\build\tcc\extract\tcc\tcc.exe -mwindows -o win_callback_test-tcc.exe win_callback_test.c
del *.obj *.exp *.lib *.res
