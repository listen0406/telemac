#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <psapi.h>
#include <strsafe.h>

#include "user_lib_injector.h"

/**
 * @def _WIN64
 *
 * @brief Compile-time guard ensuring this library is compiled for Windows x64 only.
 */
#if !defined(_WIN64)
#error "This library targets Windows x64 only."
#endif

#ifdef ENABLE_LOGGING
    #define LOG(fmt, ...) LOG(fmt, __VA_ARGS__)
#else
    #define LOG(fmt, ...) ((void)0)
#endif

/**
 * @brief Array of known TELEMAC module DLL names to probe in the process.
 */
static LPCWSTR kTelemacDlls[] =
{
    L"libapi.dll",
    L"libartemis.dll",
    L"libbief.dll",
    L"libdamocles.dll",
    L"libgaia.dll",
    L"libgretel.dll",
    L"libhermes.dll",
    L"libkhione.dll",
    L"libmascaret.dll",
    L"libnestor.dll",
    L"libparallel.dll",
    L"libpartel.dll",
    L"libpostel3d.dll",
    L"libspecial.dll",
    L"libstbtel.dll",
    L"libtelemac2d.dll",
    L"libtelemac3d.dll",
    L"libtomawac.dll",
    L"libwaqtel.dll"
};

/**
 * @brief Number of TELEMAC module names in kTelemacDlls array.
 */
static const SIZE_T kTelemacDllsCount = ARRAYSIZE(kTelemacDlls);

/**
 * @struct ModuleList
 * @brief Structure to hold a list of module handles and their base names.
 */
typedef struct
{
    HMODULE* Modules;
    LPWSTR* Names;
    SIZE_T Count;
} ModuleList;

/**
 * @struct ExportItem
 * @brief Simple container for one exported symbol from a PE module.
 */
typedef struct
{
    LPCSTR Name;   // ASCII export name within the module
    PVOID Address; // Absolute address in memory
} ExportItem;

/**
 * @struct ExportTable
 * @brief Container for all exported symbols parsed from a PE module's export directory.
 */
typedef struct
{
    ExportItem* Items; // Array of exported items
    SIZE_T Count;      // Number of exported items
} ExportTable;

/**
 * @brief Log a formatted wide-string message to stderr.
 *
 * @param fmt Format string (wide-character).
 * @param ... Variable arguments for the format string.
 */
static VOID LogMessage(LPCWSTR fmt, ...)
{
    WCHAR buf[1024];
    va_list ap;
    va_start(ap, fmt);
    StringCchVPrintfW(buf, ARRAYSIZE(buf), fmt, ap);
    va_end(ap);

    // stderr
    HANDLE hStdErr = GetStdHandle(STD_ERROR_HANDLE);
    if (hStdErr != INVALID_HANDLE_VALUE)
    {
        DWORD written;
        DWORD len = lstrlenW(buf);
        WriteFile(hStdErr, buf, len * sizeof(WCHAR), &written, NULL);
        WriteFile(hStdErr, L"\r\n", 2 * sizeof(WCHAR), &written, NULL);
    }
}

/**
 * @brief Check if a base name matches any of the known TELEMAC module names.
 *
 * @param baseName The module base name to check.
 * @return TRUE if the name matches a TELEMAC module, FALSE otherwise.
 */
static BOOL IsTelemacModule(LPCWSTR baseName)
{
    for (SIZE_T i = 0; i < kTelemacDllsCount; ++i)
    {
        if (lstrcmpiW(baseName, kTelemacDlls[i]) == 0)
            return TRUE;
    }

    return FALSE;
}

/**
 * @brief Free all resources associated with a ModuleList structure.
 *
 * @param moduleList Pointer to the ModuleList to free.
 */
static VOID FreeModuleList(ModuleList* moduleList)
{
    if (!moduleList)
        return;

    if (moduleList->Names)
    {
        for (SIZE_T i = 0; i < moduleList->Count; ++i)
        {
            if (moduleList->Names[i])
                LocalFree(moduleList->Names[i]);
        }

        LocalFree(moduleList->Names);
    }

    if (moduleList->Modules)
        LocalFree(moduleList->Modules);

    ZeroMemory(moduleList, sizeof(*moduleList));
}

/**
 * @brief Get the base name of a module into a newly allocated buffer.
 *
 * @param hModule Handle to the module.
 * @return Newly allocated wide-character string containing the base name, or
 *         NULL on failure.
 *         Caller must free the returned string.
 */
static LPWSTR GetModuleName(HMODULE hModule)
{
    WCHAR tmp[MAX_PATH];
    DWORD result = GetModuleBaseNameW(GetCurrentProcess(), hModule, tmp, ARRAYSIZE(tmp));

    if (result == 0)
        return NULL;

    SIZE_T len = lstrlenW(tmp);
    LPWSTR name = (LPWSTR)LocalAlloc(LPTR, (len + 1) * sizeof(WCHAR));
    if (!name)
        return NULL;

    StringCchCopyW(name, len + 1, tmp);
    return name;
}

/**
 * @brief Enumerate all modules in the current process and filter TELEMAC modules.
 *
 * @param out Pointer to a ModuleList structure to populate with results.
 * @return TRUE on success, FALSE on failure.
 */
static BOOL EnumerateModules(ModuleList* moduleList)
{
    if (!moduleList)
        return FALSE;

    ZeroMemory(moduleList, sizeof(*moduleList));

    HANDLE hProcess = GetCurrentProcess();
    DWORD needed = 0;

    // First call to size the buffer
    if (!EnumProcessModulesEx(hProcess, NULL, 0, &needed, LIST_MODULES_ALL))
    {
        if (GetLastError() != ERROR_INSUFFICIENT_BUFFER && needed == 0)
        {
            LOG(L"[Modules] Failed to query module size. GetLastError=%lu", GetLastError());
            return FALSE;
        }
    }

    if (needed == 0)
    {
        LOG(L"[Modules] No modules found.");
        return FALSE;
    }

    SIZE_T capacity = needed / sizeof(HMODULE);
    HMODULE* modules = (HMODULE*)LocalAlloc(LPTR, capacity * sizeof(HMODULE));
    if (!modules)
        return FALSE;

    if (!EnumProcessModulesEx(hProcess, modules, needed, &needed, LIST_MODULES_ALL))
    {
        LOG(L"[Modules] EnumProcessModulesEx failed. GetLastError=%lu", GetLastError());
        LocalFree(modules);
        return FALSE;
    }

    SIZE_T count = needed / sizeof(HMODULE);

    // Count TELEMAC modules
    SIZE_T teleCount = 0;
    for (SIZE_T i = 0; i < count; ++i)
    {
        LPWSTR modName = GetModuleName(modules[i]);
        if (modName)
        {
            BOOL isTeleMod = IsTelemacModule(modName);
            LocalFree(modName);
            if (isTeleMod)
                ++teleCount;
        }
    }

    if (teleCount == 0)
    {
        LocalFree(modules);
        return TRUE; // Not an error, simply none found
    }

    // Allocate filtered lists
    HMODULE* teleMods = (HMODULE*)LocalAlloc(LPTR, teleCount * sizeof(HMODULE));
    LPWSTR* names = (LPWSTR*)LocalAlloc(LPTR, teleCount * sizeof(LPWSTR));

    if (!teleMods || !names)
    {
        LocalFree(modules);
        if (teleMods) LocalFree(teleMods);
        if (names) LocalFree(names);
        return FALSE;
    }

    // Populate filtered list
    SIZE_T j = 0;
    for (SIZE_T i = 0; i < count; ++i)
    {
        LPWSTR modName = GetModuleName(modules[i]);
        if (modName && IsTelemacModule(modName))
        {
            teleMods[j] = modules[i];
            names[j] = modName;
            ++j;
        }
        else if (modName)
        {
            LocalFree(modName);
        }
    }

    LocalFree(modules);
    moduleList->Modules = teleMods;
    moduleList->Names = names;
    moduleList->Count = teleCount;
    return TRUE;
}

/**
 * @brief Free all resources associated with an ExportTable structure.
 *
 * @param exportTable Pointer to the ExportTable to free.
 */
static VOID FreeExportTable(ExportTable* exportTable)
{
    if (!exportTable)
        return;

    if (exportTable->Items)
        LocalFree(exportTable->Items);
    
    ZeroMemory(exportTable, sizeof(*exportTable));
}

/**
 * @brief Parse the export table from a loaded PE module.
 *
 * @param hModule Handle to the loaded module.
 * @param exportTable Pointer to an ExportTable structure to populate with results.
 * @return TRUE on success, FALSE otherwise.
 */
static BOOL GetModuleExports(HMODULE hModule, ExportTable* exportTable)
{
    if (!exportTable)
        return FALSE;

    // Reset output structure
    ZeroMemory(exportTable, sizeof(*exportTable));

    PBYTE base = (PBYTE)hModule;
    PIMAGE_DOS_HEADER dosHeader = (PIMAGE_DOS_HEADER)base;

    // Basic DOS header check
    if (dosHeader->e_magic != IMAGE_DOS_SIGNATURE)
        return FALSE;

    // Access NT headers
    PIMAGE_NT_HEADERS64 ntHeaders = (PIMAGE_NT_HEADERS64)(base + dosHeader->e_lfanew);
    if (ntHeaders->Signature != IMAGE_NT_SIGNATURE)
        return FALSE;

    if (ntHeaders->OptionalHeader.Magic != IMAGE_NT_OPTIONAL_HDR64_MAGIC)
        return FALSE;

    // Locate export directory
    IMAGE_DATA_DIRECTORY exportDir =
        ntHeaders->OptionalHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_EXPORT];

    if (exportDir.VirtualAddress == 0 || exportDir.Size == 0)
        return TRUE; // No exports

    PIMAGE_EXPORT_DIRECTORY expTable =
        (PIMAGE_EXPORT_DIRECTORY)(base + exportDir.VirtualAddress);

    DWORD numberOfNames = expTable->NumberOfNames;
    if (numberOfNames == 0)
        return TRUE;

    PDWORD nameRVAs = (PDWORD)(base + expTable->AddressOfNames);
    PDWORD funcRVAs = (PDWORD)(base + expTable->AddressOfFunctions);
    PWORD ordinals = (PWORD)(base + expTable->AddressOfNameOrdinals);

    // Allocate array for export items
    ExportItem* items = (ExportItem*)LocalAlloc(LPTR, numberOfNames * sizeof(ExportItem));
    if (!items)
        return FALSE;

    SIZE_T count = 0;

    // Iterate over exported names
    for (DWORD i = 0; i < numberOfNames; ++i)
    {
        LPCSTR name = (LPCSTR)(base + nameRVAs[i]);
        WORD ordinal = ordinals[i];
        DWORD funcRVA = funcRVAs[ordinal];

        if (funcRVA == 0)
            continue;

        // Skip forwarded exports
        BOOL forwarded = (funcRVA >= exportDir.VirtualAddress) &&
                         (funcRVA < exportDir.VirtualAddress + exportDir.Size);
        if (forwarded)
            continue;

        // Store valid export entry
        items[count].Name = name;
        items[count].Address = (PVOID)(base + funcRVA);
        ++count;
    }

    // Finalize export table
    exportTable->Items = items;
    exportTable->Count = count;
    return TRUE;
}

/**
 * @brief Find the address of a symbol exported by TELEMAC modules.
 *
 * Search through all TELEMAC modules in the provided ModuleList to find a symbol
 * matching the given ASCII name.
 *
 * @param symbolName ASCII name of the symbol to find.
 * @param moduleList Pointer to a ModuleList containing TELEMAC modules to search.
 * @return Address of the symbol if found, NULL otherwise.
 */
static PVOID FindTelemacSymbolAddress(LPCSTR symbolName, const ModuleList* moduleList)
{
    if (!symbolName || !moduleList || moduleList->Count == 0)
        return NULL;

    for (SIZE_T i = 0; i < moduleList->Count; ++i)
    {
        FARPROC proc = GetProcAddress(moduleList->Modules[i], symbolName);
        if (proc)
            return (PVOID)proc;
    }
    return NULL;
}

/**
 * @brief Install a 64-bit inline hook using absolute jump.
 *
 * @param target Address of the function to hook.
 * @param replacement Address of the replacement function.
 * @return TRUE if the hook was successfully installed, FALSE otherwise.
 */
static BOOL PlaceInlineHook(PVOID target, PVOID replacement)
{
    if (!target || !replacement)
        return FALSE;

    // Build patch: mov rax, imm64; jmp rax
    BYTE patch[12];
    patch[0] = 0x48;
    patch[1] = 0xB8;
    CopyMemory(&patch[2], &replacement, sizeof(UINT64));
    patch[10] = 0xFF;
    patch[11] = 0xE0;

    DWORD oldProtect = 0;
    if (!VirtualProtect(target, sizeof(patch), PAGE_EXECUTE_READWRITE, &oldProtect))
    {
        LOG(L"[Hook] VirtualProtect failed at %p. GetLastError=%lu", 
                   target, GetLastError());
        return FALSE;
    }

    // Write the detour
    CopyMemory(target, patch, sizeof(patch));
    FlushInstructionCache(GetCurrentProcess(), target, sizeof(patch));

    // Restore original protection
    DWORD temp;
    VirtualProtect(target, sizeof(patch), oldProtect, &temp);
    return TRUE;
}

/**
 * @brief Orchestrate the injection and hooking process.
 *
 * For each exported function in the user DLL that has a matching name in a
 * TELEMAC module, this function installs an inline hook to redirect calls from
 * TELEMAC to the user function.
 *
 * @param hUserDll Handle to the loaded User Fortran DLL.
 * @param teleMods Pointer to a ModuleList containing TELEMAC modules.
 * @return         0 on success (all applicable hooks installed),
 *                 2 if user DLL handle is invalid,
 *                 3 if failed to parse user DLL exports,
 *                 4 if no matching functions found,
 *                 5 if some hooks failed to install.
 */
static INT InjectAndHook(HMODULE hUserDll, const ModuleList* teleMods)
{
    if (!hUserDll)
        return 2;

    ExportTable userExports = {0};
    if (!GetModuleExports(hUserDll, &userExports))
    {
        LOG(L"[Exports] Failed to parse user DLL exports.");
        return 3;
    }

    LOG(L"[Exports] User DLL export count: %Iu", userExports.Count);

    SIZE_T hooksPlanned = 0, hooksInstalled = 0;

    for (SIZE_T i = 0; i < userExports.Count; ++i)
    {
        LPCSTR name = userExports.Items[i].Name;
        PVOID userFunc = userExports.Items[i].Address;
        
        if (!name || !userFunc)
            continue;

        // Does TELEMAC export the same name?
        PVOID teleAddr = FindTelemacSymbolAddress(name, teleMods);
        if (teleAddr)
        {
            ++hooksPlanned;
            // Install the inline hook at TELEMAC function address to jump to user function
            BOOL success = PlaceInlineHook(teleAddr, userFunc);
            if (success)
            {
                ++hooksInstalled;
                // Pretty-print the name as UTF-16
                WCHAR wideName[256];
                MultiByteToWideChar(CP_ACP, 0, name, -1, wideName, ARRAYSIZE(wideName));
                LOG(L"[Hook] %-30s  %p  ->  %p  [OK]", wideName, teleAddr, userFunc);
            }
            else
            {
                WCHAR wideName[256];
                MultiByteToWideChar(CP_ACP, 0, name, -1, wideName, ARRAYSIZE(wideName));
                LOG(L"[Hook] %-30s  %p  ->  %p  [FAILED]", wideName, teleAddr, userFunc);
            }
        }
    }

    FreeExportTable(&userExports);
    LOG(L"[Summary] Hooks planned: %Iu, installed: %Iu", hooksPlanned, hooksInstalled);
    
    if (hooksPlanned == 0)
        return 4;
    
    return (hooksInstalled == hooksPlanned) ? 0 : 5;
}

/**
 * @brief Load a User Fortran DLL and install hooks for matching TELEMAC functions.
 *
 * This is the main entry point for the library. It performs the following steps:
 * - Validate and load the User DLL
 * - Enumerate all TELEMAC modules present in the current process
 * - Parse exports from both the user DLL and TELEMAC modules
 * - Install inline hooks for matching function names
 *
 * @param dllPath Path to the User Fortran DLL. If NULL, defaults to
 *                "libuser_fortran.dll".
 * @return 0 if all applicable hooks were successfully installed,
 *         1 if invalid parameter or path,
 *         2 if failed to load User Fortran DLL,
 *         3 if failed to parse User Fortran DLL exports,
 *         4 if no matching functions found,
 *         5 if some hooks failed to install,
 *         6 if failed to enumerate TELEMAC modules,
 *         7 if UTF-8 to UTF-16 conversion failed.
 */
INT InjectUserLibrary(LPCWSTR dllPath)
{
    LPCWSTR userDllPath = dllPath ? dllPath : L"libuser_fortran.dll";

    DWORD fileAttributes = GetFileAttributesW(userDllPath);
    if (fileAttributes == INVALID_FILE_ATTRIBUTES)
    {
        LOG(L"[Init] User DLL path '%s' does not exist. GetLastError=%lu", 
                   userDllPath, GetLastError());
        return 1;
    }

    if (fileAttributes & FILE_ATTRIBUTE_DIRECTORY)
    {
        LOG(L"[Init] User DLL path '%s' is a directory, not a file.", userDllPath);
        return 1;
    }

    // Load user DLL in current process
    HMODULE hUserDll = LoadLibraryW(userDllPath);
    if (!hUserDll)
    {
        LOG(L"[Init] LoadLibraryW failed for '%s'. GetLastError=%lu", 
                   userDllPath, GetLastError());
        return 2;
    }

    LOG(L"[Init] User DLL loaded at %p", (PVOID)hUserDll);

    // Enumerate TELEMAC modules present in this process
    ModuleList teleMods = {0};
    if (!EnumerateModules(&teleMods))
    {
        LOG(L"[Modules] Enumeration failed.");
        FreeLibrary(hUserDll);
        return 6;
    }

    if (teleMods.Count == 0)
    {
        LOG(L"[Modules] No TELEMAC modules found in the current process.");
        FreeLibrary(hUserDll);
        FreeModuleList(&teleMods);
        return 4;
    }

    LOG(L"[Modules] Found %Iu TELEMAC modules:", teleMods.Count);
    for (SIZE_T i = 0; i < teleMods.Count; ++i)
    {
        LOG(L"         - %s @ %p", teleMods.Names[i], teleMods.Modules[i]);
    }

    // Parse user exports & hook
    INT result = InjectAndHook(hUserDll, &teleMods);
    // Clean-up (keep hUser loaded; unloading would invalidate hook targets).
    FreeModuleList(&teleMods);

    return result;
}
