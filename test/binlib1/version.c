/* Read the version resource of program.exe through the Windows API. */
#include <windows.h>

void start(void) {
    static char data[8192];
    void *value;
    UINT size;
    if (!GetFileVersionInfoW(L"program.exe", 0, sizeof(data), data))
        ExitProcess(1);
    if (!VerQueryValueW(data, L"\\", &value, &size) || size != sizeof(VS_FIXEDFILEINFO))
        ExitProcess(2);
    VS_FIXEDFILEINFO *fixed = value;
    if (fixed->dwSignature != 0xfeef04bd || fixed->dwFileVersionMS != 0x10002 ||
        fixed->dwFileVersionLS != 0x30000 || fixed->dwFileType != VFT_APP)
        ExitProcess(3);
    if (!VerQueryValueW(data, L"\\VarFileInfo\\Translation", &value, &size) ||
        size != 4 || *(DWORD *)value != 0x04b00409)
        ExitProcess(4);
    if (!VerQueryValueW(data, L"\\StringFileInfo\\040904b0\\CompanyName", &value, &size) ||
        lstrcmpW(value, L"\x65e5\x672c \xd83d\xde00"))
        ExitProcess(5);
    if (!VerQueryValueW(data, L"\\StringFileInfo\\040904b0\\OriginalFilename", &value, &size) ||
        lstrcmpW(value, L"program.exe"))
        ExitProcess(6);
    ExitProcess(0);
}
