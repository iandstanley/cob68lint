# cob68lint

Local pre-flight static linter for IBM OS American National Standard (ANS) COBOL (`IKFCBL00`, implementing the COBOL-68 standard) on MVS 3.8j (including Turnkey 5 / TK5 and Jay Moseley sysgen setups).

Edit your COBOL source files locally on Windows, Linux, FreeBSD/OpenBSD/NetBSD, or macOS with immediate feedback—catching fixed-format card errors, Area A/B margin violations, legacy `PICTURE` and `DATA DIVISION` mistakes, qualification ambiguities, COBOL-74/85 syntax creep, and intermediate arithmetic truncation traps before submitting JCL decks to Hercules.

---

## Purpose & Why `cob68lint` Exists

Modern COBOL compilers (such as GnuCOBOL in default mode) accept COBOL-85, COBOL-2002, and COBOL-2014 extensions like `END-IF`, `EVALUATE`, `INITIALIZE`, inline `PERFORM`, lowercase source text, and relaxed margin rules. ``` that compiles cleanly on a modern workstation will fail immediately when submitted to `IKFCBL00` on MVS 3.8j.

`cob68lint` bridges that gap by providing:

- **Authentic `IKFCBL00` Diagnostic ```s:** Emits the exact 8-character IBM MVS compiler message IDs (`IKF1001I` through `IKF5018I`) paired with runtime severity suffixes (`-W` Warning, `-C` Conditional, `-E` Error, `-D` Disaster).
- **Actionable Educational Guidance:** Pairs every MVS diagnostic line with a concise 1–2 sentence `TIP:` explaining the underlying COBOL-68 / MVT COBOL rule in general terms without modifying your source file.
- **Zero External Runtime Data Files:** All 555 `IKFCBL00` diagnostic messages (`ikferrs.cpy`) and educational hints (`ikfhints.cpy`) are compiled directly into the standalone binary.
- **MVS Condition ``` Parity:** Exits with standard MVS return ```s (`0` clean, `4` Warning, `8` Conditional, `12` Error, `16` Disaster/Abort) so you can gate build scripts, editors, and JCL submission workflows (`hercrdr` / `devinit`).
- **Self-Hosting Strictness:** Written entirely in strict IBM MVS COBOL (`cobc -std=mvs-strict`) under the MIT License.

---

## Prerequisites

You need **GnuCOBOL (`cobc`)** installed on your system to build `cob68lint` from source:

- **Windows:** Install GnuCOBOL for Windows (e.g., Arnold Trembley's MinGW GnuCOBOL build or MSYS2 `mingw-w64-x86_64-gnucobol`) and ensure `cobc.exe` is on your `PATH`.
- **Debian / Ubuntu Linux:**
  ```sh
  sudo apt update && sudo apt install gnucobol make
  ```
- **FreeBSD:**
  ```sh
  sudo pkg install gnucobol gmake
  ```
- **macOS (Homebrew):**
  ```sh
  brew install gnucobol make
  ```

---

## Download & Build Instructions

### 1. Clone the Repository

```sh
git clone https://github.com/iandstanley/cob68lint.git
cd cob68lint
```

### 2. Compile & Install on Windows

Run the included batch script from a Command Prompt (`cmd.exe`) or PowerShell session. The script compiles all modules using `-std=mvs-strict` and aborts immediately without installing if compilation fails:

```bat
build_install.bat
```

By default, `build_install.bat` creates `C:\bin` (if it does not already exist) and installs `cob68lint.exe` into `C:\bin\cob68lint.exe`. Add `C:\bin` to your Windows user or system `PATH` to invoke `cob68lint` from any directory.

To compile manually without installing:

```bat
cobc -x -std=mvs-strict -O2 -I. -o cob68lint.exe cob68lint.cbl ikfdiag.cbl ikfph1.cbl ikfph2.cbl ikfph3.cbl ikfph4.cbl ikfph5.cbl
```

### 3. Compile & Install on Linux, BSD, and macOS

On Linux and macOS, build and install to `/usr/local/bin` using GNU Make:

```sh
make
sudo make install
```

On FreeBSD (where BSD `make` is the default `make`), use `gmake`:

```sh
gmake
sudo gmake install
```

To install into a custom prefix (for example, `~/.local`):

```sh
make install PREFIX="$HOME/.local"
```

---

## Usage

```text
cob68lint <source-file> [-NOSEQ] [-QUOTE] [-I<dir>]
```

### Command-Line Options

| Option | Description |
| :--- | :--- |
| `<source-file>` | Path to the fixed-format COBOL-68 source file (`.cbl` or `.cob`). |
| `-NOSEQ` | Disables ascending sequence number validation in columns 1–6 (`IKF1100I`). Useful when editing unnumbered source decks locally before renumbering for MVS. |
| `-QUOTE` | Expects double quotes (`"`) instead of single quotes/apostrophes (`'`) for alphanumeric literals (mirrors the MVT `QUOTE` vs. `APOST` compiler option). |
| `-I<dir>` | Specifies a directory path to search when resolving `COPY` members. |
| `-h`, `--help`, `/?` | Displays CLI usage instructions and exits with `RC=0`. |

### Redirecting Output

All diagnostics and summary lines are written directly to `STDOUT` (`SYSOUT`), making redirection and filtering straightforward across platforms:

```sh
cob68lint MYPROG.CBL > lint_report.txt
```

### Exit / Return ```s

`cob68lint` maps its highest detected diagnostic severity directly to the process exit ``` (`RETURN-````), matching IBM MVS `IKFCBL00` conventions:

| Return ``` | Severity Suffix | Meaning |
| :--- | :--- | :--- |
| `0` | *(None)* | Clean check; no diagnostics issued. |
| `4` | `-W` | Warning issued; `IKFCBL00` continues compilation with assumptions. |
| `8` | `-C` | Conditional error; `IKFCBL00` applies a recovery substitution. |
| `12` | `-E` | Severe error; statement or clause discarded by `IKFCBL00`. |
| `16` | `-D` | Disaster / unrecoverable error or CLI file-open failure. |

---

## How `cob68lint` Works (5-Phase Architecture)

`cob68lint` mirrors the multi-phase architecture of IBM's `IKFCBL00` compiler. Rather than running ad-hoc regular expressions over raw text, it loads your source into an 80-column card image buffer and passes a shared communication area (`ikfcomm.cpy`) sequentially through five specialized compiler phases:

1. **Card Normalization & Loading (`cob68lint.cbl`):** Reads the input file line-by-line, strips Windows (`CRLF`) or Unix (`LF`) line endings, enforces physical 80-column punched-card boundaries (flagging lines exceeding 80 characters), and slices each card into Sequence (`1–6`), Indicator (`7`), Area A (`8–11`), Area B (`12–72`), and Identification (`73–80`) fields.
2. **Phase 1 — Lexer & Card Rules (`ikfph1.cbl` / `IKF1xxxI`):** Validates sequence numbers, column 7 indicators (`*`, `/`, `-`, `D`), continuation lines, punctuation spacing (periods, commas, parentheses), literal/word length limits (120-character literals, 18-digit numbers, 30-character words), and Area A vs. Area B placement, emitting a normalized token stream.
3. **Phase 2 — `ENVIRONMENT` & `DATA DIVISION` (`ikfph2.cbl` / `IKF2xxxI`):** Verifies mandatory division ordering (`IDENTIFICATION`, `ENVIRONMENT`, `DATA`, `PROCEDURE`), validates `SELECT ... ASSIGN` system names, parses record hierarchies (`01`–`49`, `66`, `77`, `88`), expands and validates `PICTURE` strings, checks `REDEFINES` and `OCCURS` constraints, and builds the in-memory symbol table with exact MVS byte lengths.
4. **Phase 3 — Cross-Reference & Qualification (`ikfph3.cbl` / `IKF3xxxI`):** Registers `PROCEDURE DIVISION` section and paragraph labels, resolves every identifier reference against the symbol table, walks `OF`/`IN` qualification chains to verify uniqueness, and validates `CORRESPONDING`, `SEARCH`/`SEARCH ALL`, and special register usage.
5. **Phase 4 — `PROCEDURE DIVISION` & COBOL-68 Guardrails (`ikfph4.cbl` / `IKF4xxxI`):** Parses statements verb-by-verb, rejects post-1968 COBOL-74/85 syntax (such as `END-IF`, `EVALUATE`, `INITIALIZE`, `INSPECT`, and inline `PERFORM`), checks operand type compatibility (`MOVE`, arithmetic, conditionals), and enforces `PERFORM ... THRU`, `GO TO`, `ALTER`, `EXIT`, and file I/O rules.
6. **Phase 5 — ```-Generation Limits (`ikfph5.cbl` / `IKF5xxxI`):** Simulates `IKFCBL00` ```-generation constraints, catching zero constant divisors, alphanumeric moves exceeding 18 bytes into numeric targets, 18-digit intermediate arithmetic precision truncation, literal-to-literal numeric comparisons, and subscript address cell overflows (>255 cells).

If any phase encounters an unrecoverable error and sets the abort flag, downstream phases are skipped cleanly and the final diagnostic summary is emitted. Detailed breakdowns of every check and diagnostic ``` per phase are documented in the phase reference files (`PHASE1.md` through `PHASE5.md`).

---

## Repository Structure

```text
cob68lint/
├── cob68lint.cbl      # Main CLI driver, 80-column loader, and return-``` reporter
├── ikfdiag.cbl        # Binary search diagnostic emitter and educational tip formatter
├── ikfph1.cbl         # Phase 1: Lexer, margins, sequence numbers, and continuations
├── ikfph2.cbl         # Phase 2: ENVIRONMENT & DATA DIVISION, PICTURE, symbol builder
├── ikfph3.cbl         # Phase 3: Cross-reference, OF/IN qualification, CORRESPONDING/SEARCH
├── ikfph4.cbl         # Phase 4: PROCEDURE DIVISION verbs, operands, COBOL-68 rules
├── ikfph5.cbl         # Phase 5: ```-gen limits and intermediate arithmetic truncation
├── ikfcomm.cpy        # Shared communication area (cards, tokens, symbol table)
├── ikferrs.cpy        # Embedded 555-entry IKFCBL00 diagnostic message table
├── ikfhints.cpy       # Embedded COBOL-68 educational guidance table
├── Makefile           # Build and install rules for Linux, BSD, and macOS
├── build_install.bat  # Build and C:\bin install script for Windows
├── LICENSE            # MIT License
└── README.md          # Project overview and build guide
```

---

## License

This project is licensed under the **MIT License**. See the `LICENSE` file for details.
