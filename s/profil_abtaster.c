// Abtaster für s/profil.mjs (nur Windows, ohne Adminrechte): startet ein Programm, hält dessen
// Hauptfaden etwa jede Millisekunde an und schreibt den Aufrufstapel, eine Zeile je Probe, innerster
// Rahmen zuerst. Adressen im Programm stehen relativ zum Modulanfang, fremde Module als »!name«.
//
// Aufruf: profil_abtaster <ausgabe> <programm.exe> [argumente ...]
#include <windows.h>
#include <dbghelp.h>
#include <stdio.h>
#include <wchar.h>

#pragma comment(lib, "dbghelp.lib")

enum { MAX_RAHMEN = 400 };

static void
rahmen_schreiben(FILE* ziel, HANDLE prozess, DWORD64 adresse, DWORD64 haupt)
{
    DWORD64 basis = SymGetModuleBase64(prozess, adresse);
    if (basis == 0)
    {
        // Nach dem Start geladene Module kennt dbghelp erst nach einer Auffrischung
        SymRefreshModuleList(prozess);
        basis = SymGetModuleBase64(prozess, adresse);
    }
    if (basis == haupt && basis != 0)
    {
        fprintf(ziel, "%llx ", (unsigned long long)(adresse - basis));
        return;
    }
    IMAGEHLP_MODULEW64 modul = { .SizeOfStruct = sizeof(modul) };
    if (basis != 0 && SymGetModuleInfoW64(prozess, basis, &modul))
    {
        fprintf(ziel, "!%ls ", modul.ModuleName);
    }
    else
    {
        fprintf(ziel, "!unbekannt ");
    }
}

int
wmain(int argc, wchar_t** argv)
{
    if (argc < 3)
    {
        fprintf(stderr, "Aufruf: profil_abtaster <ausgabe> <programm.exe> [argumente ...]\n");
        return 2;
    }
    FILE* ziel = _wfopen(argv[1], L"w");
    if (ziel == NULL)
    {
        fprintf(stderr, "Ausgabedatei lässt sich nicht öffnen\n");
        return 2;
    }

    static wchar_t zeile[32768];
    size_t n = 0;
    for (int i = 2; i < argc; ++i)
    {
        int m = swprintf(zeile + n, 32768 - n, L"%ls\"%ls\"", i > 2 ? L" " : L"", argv[i]);
        if (m < 0)
        {
            fprintf(stderr, "Befehlszeile zu lang\n");
            return 2;
        }
        n += (size_t)m;
    }

    SECURITY_ATTRIBUTES erben = { .nLength = sizeof(erben), .bInheritHandle = TRUE };
    HANDLE nul = CreateFileW(L"NUL", GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, &erben, OPEN_EXISTING, 0, NULL);
    STARTUPINFOW start = { .cb = sizeof(start), .dwFlags = STARTF_USESTDHANDLES, .hStdOutput = nul,
        .hStdError = GetStdHandle(STD_ERROR_HANDLE) };
    PROCESS_INFORMATION kind = { 0 };
    if (!CreateProcessW(argv[2], zeile, NULL, NULL, TRUE, 0, NULL, NULL, &start, &kind))
    {
        fprintf(stderr, "Programm startet nicht (Fehler %lu)\n", GetLastError());
        return 2;
    }

    HANDLE uhr = CreateWaitableTimerExW(NULL, NULL, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS);
    LARGE_INTEGER abstand = { .QuadPart = -10000 };     // 1 ms in Schritten von 100 ns
    SymSetOptions(SYMOPT_DEFERRED_LOADS);
    DWORD64 haupt = 0;
    while (WaitForSingleObject(kind.hProcess, 0) == WAIT_TIMEOUT)
    {
        if (uhr != NULL && SetWaitableTimer(uhr, &abstand, 0, NULL, NULL, FALSE))
        {
            WaitForSingleObject(uhr, INFINITE);
        }
        else
        {
            Sleep(1);
        }
        if (haupt == 0)
        {
            // Gelingt erst, wenn der Lader des Kindes so weit ist
            if (!SymInitializeW(kind.hProcess, NULL, TRUE))
            {
                SymCleanup(kind.hProcess);
                continue;
            }
            wchar_t* name = wcsrchr(argv[2], L'\\');
            name = name != NULL ? name + 1 : argv[2];
            wchar_t kurz[MAX_PATH];
            wcsncpy(kurz, name, MAX_PATH - 1);
            kurz[MAX_PATH - 1] = 0;
            wchar_t* punkt = wcsrchr(kurz, L'.');
            if (punkt != NULL)
            {
                *punkt = 0;
            }
            DWORD64 gefunden = 0;
            MEMORY_BASIC_INFORMATION info;
            for (BYTE* p = NULL; VirtualQueryEx(kind.hProcess, p, &info, sizeof(info)) == sizeof(info);
                 p = (BYTE*)info.BaseAddress + info.RegionSize)
            {
                IMAGEHLP_MODULEW64 modul = { .SizeOfStruct = sizeof(modul) };
                if (info.Type == MEM_IMAGE && info.BaseAddress == info.AllocationBase &&
                    SymGetModuleInfoW64(kind.hProcess, (DWORD64)info.AllocationBase, &modul) &&
                    _wcsicmp(modul.ModuleName, kurz) == 0)
                {
                    gefunden = (DWORD64)info.AllocationBase;
                    break;
                }
            }
            if (gefunden == 0)
            {
                SymCleanup(kind.hProcess);
                continue;
            }
            haupt = gefunden;
        }

        if (SuspendThread(kind.hThread) == (DWORD)-1)
        {
            break;
        }
        CONTEXT stand = { .ContextFlags = CONTEXT_FULL };
        DWORD64 rahmen[MAX_RAHMEN];
        int anzahl = 0;
        if (GetThreadContext(kind.hThread, &stand))
        {
            STACKFRAME64 r = { 0 };
            r.AddrPC = (ADDRESS64){ .Offset = stand.Rip, .Mode = AddrModeFlat };
            r.AddrFrame = (ADDRESS64){ .Offset = stand.Rbp, .Mode = AddrModeFlat };
            r.AddrStack = (ADDRESS64){ .Offset = stand.Rsp, .Mode = AddrModeFlat };
            while (anzahl < MAX_RAHMEN &&
                   StackWalk64(IMAGE_FILE_MACHINE_AMD64, kind.hProcess, kind.hThread, &r, &stand, NULL,
                       SymFunctionTableAccess64, SymGetModuleBase64, NULL) &&
                   r.AddrPC.Offset != 0)
            {
                // Rücksprungadressen zeigen hinter den Aufruf; eins davor liegt die richtige Zeile
                rahmen[anzahl] = r.AddrPC.Offset - (anzahl > 0 ? 1 : 0);
                ++anzahl;
            }
        }
        ResumeThread(kind.hThread);
        for (int i = 0; i < anzahl; ++i)
        {
            rahmen_schreiben(ziel, kind.hProcess, rahmen[i], haupt);
        }
        if (anzahl > 0)
        {
            fputc('\n', ziel);
        }
    }
    WaitForSingleObject(kind.hProcess, INFINITE);
    DWORD ende = 1;
    GetExitCodeProcess(kind.hProcess, &ende);
    fclose(ziel);
    return (int)ende;
}
