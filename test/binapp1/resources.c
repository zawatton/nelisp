/* Read the icon and the version of planner.exe through the Windows API. */
#include <windows.h>
#include <shellapi.h>
#include <string.h>

int main(void) {
    static char data[8192];
    void *value;
    UINT size;
    HMODULE module = LoadLibraryExA("planner.exe", NULL, LOAD_LIBRARY_AS_DATAFILE);
    if (!module)
        return 1;
    HRSRC group = FindResourceA(module, MAKEINTRESOURCEA(1), RT_GROUP_ICON);
    if (!group || SizeofResource(module, group) != 20)
        return 2;
    if (!FindResourceA(module, MAKEINTRESOURCEA(1), RT_MANIFEST))
        return 3;
    HICON icon = LoadImageA(module, MAKEINTRESOURCEA(1), IMAGE_ICON, 16, 16, 0);
    if (!icon)
        return 4;
    if (!GetFileVersionInfoA("planner.exe", 0, sizeof data, data) ||
        !VerQueryValueA(data, "\\", &value, &size))
        return 5;
    VS_FIXEDFILEINFO *fixed = value;
    if (fixed->dwFileVersionMS != 0x20000 || fixed->dwFileVersionLS != 0x70000)
        return 6;
    if (!VerQueryValueA(data, "\\StringFileInfo\\040904B0\\FileDescription", &value, &size) ||
        strcmp(value, "Plan reports"))
        return 7;
    return 0;
}
