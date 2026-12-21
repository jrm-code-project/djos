@rem Builds the Win32 programs that DJOS's tests of D151 run (clc/clc-programs-win32.lisp), with Microsoft's C++
@rem compiler: NAME.exe has the C++ library inside, NAME-md.exe takes it from vcruntime140.dll and msvcp140.dll.
@rem Run it here, in a "x64 Native Tools" command prompt.
for %%f in (threads exceptions sockets network ending) do cl /nologo /EHs /std:c++20 /O2 /MT /Brepro %%f.cpp /Fe%%f.exe /link /Brepro synchronization.lib ws2_32.lib kernel32.lib
for %%f in (threads exceptions network) do cl /nologo /EHs /std:c++20 /O2 /MD /Brepro %%f.cpp /Fe%%f-md.exe /link /Brepro synchronization.lib ws2_32.lib
del *.obj
