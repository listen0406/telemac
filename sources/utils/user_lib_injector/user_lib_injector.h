/**
 * @file user_lib_injector.h
 * @brief A tiny Windows x64 library that loads a user DLL and hooks
 *        exported functions by installing 64-bit inline detours on
 *        TELEMAC module functions.
 *
 * @details
 * The entry point is the function:
 *   int InjectUserLibrary(LPCWSTR dllPath)
 *
 * @note Safety note: This uses a simple 12-byte absolute jump detour
 *       (mov rax, imm64; jmp rax). It assumes the target function prologue
 *       is >= 12 bytes and patchable.
 */
#ifndef USER_LIB_INJECTOR_H
#define USER_LIB_INJECTOR_H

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
INT InjectUserLibrary(LPCWSTR dllPath);

#endif
