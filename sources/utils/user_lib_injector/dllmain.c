#include <windows.h>
#include <shlwapi.h>

#include "user_lib_injector.h"

/**
 * @brief Check if the current process corresponds to one of the TELEMAC
 * executables.
 *
 * @return TRUE if the process is a TELEMAC executable, FALSE otherwise.
 */
static BOOL IsTelemacProcess(VOID)
{
    WCHAR exePath[MAX_PATH];
    DWORD pathLen = GetModuleFileNameW(NULL, exePath, MAX_PATH);
    if (pathLen == 0 || pathLen == MAX_PATH)
        return FALSE;

    // Extract filename
    LPCWSTR exeName = PathFindFileNameW(exePath);

    // List of allowed TELEMAC executables
    LPCWSTR allowedExes[] =
    {
        L"artemis.exe",
        L"postel3d.exe",
        L"stbtel.exe",
        L"telemac2d.exe",
        L"telemac3d.exe",
        L"tomawac.exe"
    };

    for (int i = 0; i < ARRAYSIZE(allowedExes); ++i)
    {
        if (lstrcmpiW(exeName, allowedExes[i]) == 0)
            return TRUE;
    }

    return FALSE;
}

/**
 * @brief Entry point for User Fortran library injector. This function is
 * called by the system when the DLL if loaded or unloaded from a process or
 * thread. Here, it handles process attach to perform the injetion of any
 * User Fortran DLL that may be present in the current TELEMAC process.
 *
 * @param hinstDLL    Handle to the DLL module.
 * @param fdwReason   Reason for calling function.
 * @param lpvReserved Reserved parameter.
 * @return TRUE on success, FALSE otherwhise.
 */
BOOL WINAPI DllMain(HINSTANCE hinstDLL, DWORD fdwReason, LPVOID lpvReserved)
{
    BOOL result = TRUE;

    switch (fdwReason)
    {
    case DLL_PROCESS_ATTACH:
        // Disable thread notifications to improve performance
        DisableThreadLibraryCalls(hinstDLL);

        // Only perform automatic injection if the current process is one of
        // the TELEMAC executables
        if (IsTelemacProcess())
        {
            // A User Fortran DLL might not be present: in this case the injection
            // function returns 1, meaning that the library was not found, however
            // it is not considered a fatal error here. All other return codes
            // indicate a failure to load or hook, and are treated as such.
            result = InjectUserLibrary(NULL) < 2;
        }
        break;
    case DLL_PROCESS_DETACH:
    case DLL_THREAD_ATTACH:
    case DLL_THREAD_DETACH:
        break;
    }

    return result;
}
