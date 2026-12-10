# Projekt-z-JP-nr-3
Projekt, do którego instrukcji człowiek nigdy nie przyłożył ręki.

# Instrukcja Ustawienia Środowiska Haskell dla GHC 9.X

### Instalacja narzędzi

Aby zainstalować, co potrzeba, musicie wykonać tą komendę:

```powershell
Set-ExecutionPolicy Bypass -Scope Process -Force;[System.Net.ServicePointManager]::SecurityProtocol = [System.Net.ServicePointManager]::SecurityProtocol -bor 3072; try { & ([ScriptBlock]::Create((Invoke-WebRequest https://www.haskell.org/ghcup/sh/bootstrap-haskell.ps1 -UseBasicParsing))) -Interactive -DisableCurl } catch { Write-Error $_ }
```

Po jej uruchomieniu pojawią się wstępnie prompty z pytaniami. Możecie na wszystko dać tak, bo dotyczą one dodatkowych opcji debugowania i pokazywania błędów, opcje dodania plików do deinstalacji plików na pulpicie, co jest mega git i itd.

Dajcie temu trochę czasu, aż wszystko się ustawi i jeśli windows się nie czepiał, to powinno być gotowe, używamy komendy ghc do kompilacji, więc ghc --version w powershellu i będzie okej.

**Jeśli instalujecie na linux, to jest też taka opcja, używacie wtedy:**

```bash
curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
```

### Kompilacja Programu

Zgodnie z zaleceniami instrukcji pana Czarka, używamy:

```powershell
ghc -02 -Wall -isrc --make app/Main.hs -o hasklab
./hasklab
```

**Oczywiście możecie wybrać, aby kompilować tylko konkretny plik, np:**

```powershell
ghc -fno-code -Wall -iHaskLab\src HaskLab\src\HaskLab\Audit.hs
```

### Uruchamianie Programu

Na linuxe starczy:

```bash
./hasklab < EXAMPLES.txt
lub
./hasklab
```
Na windowsie:

```powershell
Get-Content EXAMPLES.txt | ./hasklab
lub
./hasklab
```