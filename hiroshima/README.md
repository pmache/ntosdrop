# Hiroshima: programy z pierwszego Xboxa na NT

`xbeload.exe` ładuje plik `.xbe` i uruchamia go jako zwykły program użytkownika.
`hiroshima.dll` zastępuje przy tym jądro Xboxa (`xboxkrnl.exe`).

To eksperyment oddzielony od historycznego drzewa: niczego w nim nie zmienia,
nie używa kodu WRK i nie wymaga firmware'u Xboxa.

## Kompilacja i testy

Potrzebne są MinGW-w64 (`gcc-mingw-w64-i686`), `make`, Python 3 oraz 32-bitowe
Wine do testów.

    make
    make test

Testy przechodzą w Wine 9.0. Trzy programy testowe działają też w ReactOS 0.4.14
(NT 5.2, kompilacja 3790). Na Windows Server 2003 i jądrze NTOSDrop program nie
był jeszcze uruchamiany.

Uruchomienie w Windows, z oboma plikami w jednym katalogu:

    xbeload.exe hello.xbe

Tekst programu trafia na standardowe wyjście, a komunikaty `xbeload:` na wyjście
błędów. Kody wyjścia: 2 to uszkodzony plik, 3 to brakująca funkcja, 4 to awaria
programu.

## Kompilacja jądra NTOSDrop

    ./build-kernel.sh katalog-wyjściowy

Skrypt kompiluje kopię drzewa starym kompilatorem z `tools/x86` pod Wine, bez
zmian w kodzie, i nadaje jej własny znacznik wersji. Jądro startowało w QEMU na
jednym procesorze ze sterownikami ReactOS 0.4.14, z `halacpim.dll`
i `halmacpi.dll`, aż do ładowania rejestru. Przy dwóch procesorach kończyło
błędem STOP 0x0A, a przyczyna nie jest wyjaśniona. Na Windows Server 2003 SP1
nie było jeszcze uruchamiane.

## Jak to działa

1. `xbeload.exe` jest zlinkowany pod adres 0x10000 i zajmuje 64 MB, więc NT
   rezerwuje dla niego dokładnie ten obszar, którego oczekuje program z Xboxa.
2. `hiroshima.dll` sprawdza plik, a potem nadpisuje nim ten obszar.
3. Numery funkcji jądra w tabeli importów zamienia na adresy własnych funkcji.
   Brakująca funkcja zatrzymuje program dopiero przy wywołaniu i podaje nazwę.

## Co jest obsługiwane

`DbgPrint`, `ExAllocatePool`, `ExFreePool`, `HalReturnToFirmware`,
`KeDelayExecutionThread`, `KeQueryPerformanceCounter`,
`KeQueryPerformanceFrequency`, `PsTerminateSystemThread`, `RtlInitAnsiString`
i `XboxKrnlVersion`.

Nie ma jeszcze wątków, plików, TLS, danych jądra pod rejestrem FS, instrukcji
uprzywilejowanych, sekcji ładowanych na żądanie, grafiki ani dźwięku. Skróty
SHA-1 sekcji i podpis pliku nie są sprawdzane. Gry i większość programów
z nxdk na razie nie ruszą.

Nazwy eksportów w `xboxkrnl_names.h` pochodzą z pakietu
[xbe](https://crates.io/crates/xbe) (CC0). Format pliku opisuje
[xboxdevwiki](https://xboxdevwiki.net/XBE).
