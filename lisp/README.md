<div align="center">

# ANS AutoLISP Library

**Discipline-based AutoLISP tooling, .NET plugin loading, autoloaders, and a compiler workflow for AutoCAD.**

![Language](https://img.shields.io/badge/language-AutoLISP%20%2F%20Visual%20LISP-blue)
![.NET](https://img.shields.io/badge/.NET-NETLOAD%20assemblies-purple)
![Platform](https://img.shields.io/badge/platform-AutoCAD%202015%2B-red)
![OS](https://img.shields.io/badge/OS-Windows-lightgrey)
![Deployment](https://img.shields.io/badge/deploy-compiled%20.FAS%20%2B%20.DLL-success)

</div>

---

## Table of Contents

- [Overview](#overview)
- [Features](#features)
- [How It Works](#how-it-works)
- [Directory Structure](#directory-structure)
- [Requirements](#requirements)
- [Installation](#installation)
- [.NET Assembly Loading](#net-assembly-loading)
- [Compiling LISP to FAS (`XFAS`)](#compiling-lisp-to-fas-xfas)
- [Authoring Functions for the Autoloader](#authoring-functions-for-the-autoloader)
- [Customizing for Your Environment](#customizing-for-your-environment)
- [Security Model](#security-model)
- [Troubleshooting](#troubleshooting)
- [Roadmap](#roadmap)
- [Contributing](#contributing)
- [Author](#author)
- [License](#license)

---

## Overview

This repository contains the AutoLISP functions, per-discipline autoloaders, and compilation tooling used to deploy CAD automation across engineering teams. It is built around four ideas:

1. **One autoloader per discipline.** Each discipline (Civil, Electrical, HV, Structural) has its own `acaddoc.lsp` that loads a shared global library, that discipline's tools, and any .NET plugins into every drawing.
2. **Compiled code only.** The autoloaders load `.fas` files exclusively. Source `.lsp` files must be reviewed and compiled before they reach users, which keeps unvetted code out of production.
3. **Layered, configurable security.** Load folders are registered in `TRUSTEDPATHS` automatically, and `SECURELOAD` can be raised or lowered to suit the level of security required.
4. **Self-documenting loads.** As each tool loads, it prints its command name and a short description to the AutoCAD command line, so users can see what is available in their session.

The folder structure is opinionated but fully configurable. It can be pointed at any shared drive, cloud-synced folder (e.g. Autodesk Docs / ACC), or local path to fit other workflows.

---

## Features

| Feature | Description |
| --- | --- |
| **Discipline autoloaders** | Drop-in `acaddoc.lsp` files for `CIVIL`, `ELECTRICAL`, `HV`, and `STRUCTURAL`. Identical apart from one value. |
| **Global function library** | Common tools in `ANS\Global` load first, so discipline code can rely on them at load time. |
| **FAS-only loading** | Only compiled `.fas` files are loaded, enforcing a review-then-compile release step. |
| **.NET plugin loading** | `.dll` assemblies are cached locally and loaded with `NETLOAD` once per AutoCAD session. |
| **Hot-updatable plugins** | Because assemblies load from a local cache, the shared copy can be replaced while users have AutoCAD open. |
| **Trusted path registration** | The exact folders the loader uses are added to `TRUSTEDPATHS` (no sub-folder wildcards). |
| **Configurable `SECURELOAD`** | Set to suit the security level needed; see [Security Model](#security-model). |
| **Load logger** | `Load:DescriptionLog` prints each command and description to the command line on startup. |
| **Manual reload** | `LISP_LOAD` re-runs the loader on demand without reopening the drawing. |
| **`XFAS` compiler GUI** | DCL dialog for batch compiling `.lsp` → `.fas` with source/destination browsing and multi-select. |
| **Graceful failure** | Missing folders and failed loads are reported at the command line instead of raising errors. |

---

## How It Works

When AutoCAD opens a drawing, it finds `acaddoc.lsp` on the support file search path and runs it:

```mermaid
flowchart TD
    A[Drawing opened] --> B[AutoCAD finds acaddoc.lsp<br/>on Support File Search Path]
    B --> C["(vl-load-com)"]
    C --> D["(c:lisp_load)"]
    D --> E["Create %LOCALAPPDATA%\ANS\NetLoad<br/>cache folder if missing"]
    E --> F["Add acaddoc, Global, Load and<br/>cache folders to TRUSTEDPATHS"]
    F --> G[Apply SECURELOAD setting]
    G --> H["Load *.fas from AutoLISP\ANS\Global"]
    H --> I["Load *.fas from AutoLISP\&lt;DISCIPLINE&gt;\Load"]
    I --> J{"Each *.dll in DLL Loadout<br/>already loaded this session?"}
    J -- Yes --> K[Skip]
    J -- No --> L[Copy to local cache<br/>→ NETLOAD cached copy]
    K --> M[Clear Load:FileName<br/>→ Load:SetSystemVariables]
    L --> M
```

Example command line output on drawing open:

```text
Loading compiled "General ANS" AutoLISP files...

>> LOADED: ANS-EXAMPLE.FAS
   - Callback:    EXTOOL
   - Description: Short description of what the command does.
------------------------------------------------

Loading compiled "STRUCTURAL" AutoLISP files...
...

Caching and loading .NET Assemblies...

>> LOADED: ANS.PLUGIN.DLL
   - Callback:    N/A
   - Description: Managed .NET Assembly Plugin Extension
------------------------------------------------
```

If a LISP folder cannot be found, the loader reports it and continues:

```text
Compiled "STRUCTURAL" AutoLISP functions failed to load. Directory not found.
Directory: "C:\_ACC\ACCDocs\ANS Team\...\AutoLISP\STRUCTURAL\Load"
```

---

## Directory Structure

### Shared deployment layout

All paths are built from a single base directory (`dir`, default shown):

```text
C:\_ACC\ACCDocs\ANS Team\ANS_STD\Project Files\05_SOFTWARE_SUPPORT\
│
├── AutoLISP\
│   ├── ANS\
│   │   └── Global\                  ← Shared .fas library (loaded first, all disciplines)
│   │
│   ├── CIVIL\
│   │   └── Load\                    ← Civil .fas files
│   │       └── Support\
│   │           └── acaddoc.lsp      ← Civil autoloader
│   ├── ELECTRICAL\
│   │   └── Load\ ...
│   ├── HV\
│   │   └── Load\ ...
│   └── STRUCTURAL\
│       └── Load\ ...
│
└── DLL Loadout\                     ← .NET assemblies (.dll), shared by all disciplines
```

### Per-user cache (created automatically)

```text
%LOCALAPPDATA%\ANS\
└── NetLoad\                         ← Local copies of each .dll; AutoCAD loads from here
```

> [!NOTE]
> `acaddoc.lsp` lives in a `Support` **subfolder** beneath `Load`. The loader only scans the top level of each folder (`vl-directory-files ... 1`), so the autoloader can never load itself and cause a recursive loop.

### Repository contents

| Path | Purpose |
| --- | --- |
| `<DISCIPLINE>/Load/Support/acaddoc.lsp` | Discipline autoloader. The four files are identical apart from the `dsp` value. |
| `<DISCIPLINE>/...` | Discipline-specific `.lsp` source. |
| `ANS/Global/...` | Shared `.lsp` source used by every discipline. |
| `CMP-Lisp_To_FAS_Compiler.lsp` | Source for the `XFAS` compiler dialog. |

> Compiled `.fas` and `.dll` files are build output. Consider adding them to `.gitignore` and distributing them through the deployment directory rather than version control.

---

## Requirements

- **AutoCAD 2015 (R20.0) or newer** on Windows (vertical products such as Civil 3D are also supported).
- Read access to the deployment directory for all users.
- Write access to `%LOCALAPPDATA%` (standard for Windows user accounts).
- .NET assemblies compiled against the .NET version required by the target AutoCAD release.
- For compiling LISP: an allow-listed Autodesk account and the **Visual LISP IDE (VLIDE)**.

---

## Installation

### 1. Deploy the files

Copy or sync the directory structure above to the base path. If you use a different path, see [Customizing for Your Environment](#customizing-for-your-environment).

### 2. Add the discipline's Support folder to AutoCAD

For each user, add **only their discipline's** `Support` folder to the search path:

1. Run `OPTIONS` → **Files** tab.
2. Expand **Support File Search Path** → **Add** → **Browse**.
3. Select, for example:
   ```text
   ...\AutoLISP\STRUCTURAL\Load\Support
   ```
4. Use **Move Up** to place it above any other folder that may contain an `acaddoc.lsp`.
5. Click **Apply** → **OK**.

No manual `TRUSTEDPATHS` setup is required; the loader registers its own folders on first run.

> [!TIP]
> To roll this out at scale, add the path to a shared AutoCAD profile (`.arg`) or your deployment image instead of configuring each workstation by hand.

### 3. Verify

Open or create a drawing and check the command line for the loading banners. To reload LISP without reopening the drawing, type:

```text
Command: LISP_LOAD
```

> `LISP_LOAD` reloads all `.fas` files but skips any `.dll` already loaded in this AutoCAD session. See [.NET Assembly Loading](#net-assembly-loading).

---

## .NET Assembly Loading

`Load:LocalizeDLLFiles` handles compiled C#/.NET plugins placed in `DLL Loadout`.

### Why a local cache?

Once AutoCAD loads a `.dll`, Windows locks the file until AutoCAD closes, and a .NET assembly cannot be unloaded mid-session. Loading directly from the shared ACC folder would block every update while anyone has AutoCAD open. Instead, the loader:

1. Copies each `.dll` from `DLL Loadout` to `%LOCALAPPDATA%\ANS\NetLoad\`.
2. Runs `NETLOAD` on the **local** copy (with `FILEDIA` temporarily set to `0`).
3. Records the file name in the Visual LISP blackboard (`*Load:NetLoaded*`), which is shared by every drawing in the session.

The shared copy stays unlocked, so new builds can be published at any time.

### Behavior

| Situation | Result |
| --- | --- |
| First drawing of a session | Each `.dll` is cached and loaded. |
| Additional drawings / `LISP_LOAD` | Already-loaded assemblies are skipped (`NETLOAD` runs once per session). |
| Updated `.dll` published | Picked up the next time AutoCAD starts. |
| Cached copy locked by another AutoCAD session | The existing cached copy is loaded and a note is printed: *"...is in use by another AutoCAD session, the cached copy was loaded. Close all AutoCAD sessions to pick up updates."* |
| Copy fails | `Unable to cache <name>. It was not loaded.` |
| `NETLOAD` fails | `Unable to load <name>.` |
| `DLL Loadout` folder missing | .NET loading is skipped silently. |

> [!NOTE]
> The `Load:DescriptionLog "N/A" ...` call for assemblies is a placeholder for testing. In production, each assembly should print its own command details from its `IExtensionApplication.Initialize()` method.

---

## Compiling LISP to FAS (`XFAS`)

`XFAS` is a dialog-based compiler that converts `.lsp` source into the `.fas` files the autoloaders consume.

| | |
| --- | --- |
| **Command** | `XFAS` |
| **Source** | `CMP-Lisp_To_FAS_Compiler.lsp` |
| **Version** | 1.0.0 (May 31, 2024) |
| **Minimum AutoCAD** | 2015 (R20.0) |
| **Compile mode** | `vlisp-compile` standard mode (`'st`) |

### Usage

1. Open the Visual LISP IDE: `Command: VLIDE` (it must remain open while compiling).
2. Load the compiler source (`APPLOAD`) if it is not already loaded, then run:
   ```text
   Command: XFAS
   ```
3. In the **LSP Input** section, **Browse** to the source folder. All `.lsp` files in it are listed.
4. Select individual files (multi-select supported), or tick **Include all LSP's in directory**.
5. In the **FAS Output** section, leave **Compile to same directory** ticked, or untick it and **Browse** to a different destination (for example, the discipline `Load` folder).
6. Click **OK**.

### Results

- On success, the command line reports: `LISP source code(s) compiled successfully.`
- Any files that fail to compile are listed in an alert dialog.
- File Explorer opens at the destination folder.

### Dialog validation

`XFAS` will not run until all of the following pass; failures are shown in the dialog's error line:

- Source and destination directories are not blank and exist.
- The source folder contains at least one `.lsp` file.
- At least one file is selected.

### Access control

Compilation is restricted to the Autodesk accounts listed in `usrs_list`, matched against the `ONLINEUSERNAME` system variable (case-insensitive):

```lisp
(setq usrs_list
	(list
		"first.lastXXXXX"
		;; add approved compiler users here
	)
)
```

Unauthorized users see: `You do not have permission to run this command. Contact CAD admin for permission.`

### Housekeeping

The dialog is generated at runtime as a temporary `XFAS*.dcl` file in `%TEMP%`. It is removed when the command finishes or exits through the error handler.

---

## Authoring Functions for the Autoloader

Every file loaded by the autoloader can announce itself using the global helper `Load:DescriptionLog`. The loader sets `Load:FileName` to the current file name immediately before loading it, so each source file only needs to supply the command and description.

### Template

```lisp
;; ANS-ExampleTool.lsp

(defun c:EXTOOL ( / )
	(ECHO:LogWrapper "ANS-ExampleTool.lsp" "EXTOOL" ExampleToolMain)
)

(defun ExampleToolMain ( / )
	;; ... command logic ...
	(princ)
)

;(Load:DescriptionLog "EXTOOL" "Short description of what the command does.")
```

- Keep the `Load:DescriptionLog` line **commented out** while testing manually, and **uncomment it** before compiling for release.
- Don't call `(vl-load-com)` in individual files; `acaddoc.lsp` already does this for every drawing.
- `Load:FileName` is cleared once loading finishes, so a released file loaded by hand later (e.g. with `APPLOAD`) will error on `Load:DescriptionLog`. Load released `.fas` files through `LISP_LOAD`.

### Release workflow

```text
Write / edit .lsp  →  Peer review  →  Compile with XFAS  →  Copy .fas to target folder  →  Users pick it up on next drawing open / LISP_LOAD
```

| Code type | Target folder |
| --- | --- |
| Shared library / multi-discipline tools | `AutoLISP\ANS\Global` |
| Discipline-specific tools | `AutoLISP\<DISCIPLINE>\Load` |
| .NET plugins (`.dll`) | `DLL Loadout` |

---

## Customizing for Your Environment

The four `acaddoc.lsp` files are identical except for the discipline value, making them easy to adapt.

### Change the discipline

```lisp
(setq dsp "STRUCTURAL")   ; folder name under AutoLISP\
```

### Change the base directory

```lisp
(setq dir "C:\\_ACC\\ACCDocs\\ANS Team\\ANS_STD\\Project Files\\05_SOFTWARE_SUPPORT\\")
```

Replace this with your own location, keeping the trailing `\\`. Backslashes must be escaped in AutoLISP strings. Examples:

```lisp
"\\\\fileserver\\CAD\\Software\\"          ; UNC network share
"D:\\Standards\\Software\\"                ; Local or mapped drive
```

### Change individual folders

All load locations are defined together in the `;;;MAIN;;;` block:

```lisp
(setq
	glb (strcat dir "AutoLISP\\ANS\\Global")				;; GENERAL ANS FUNCTIONS (LIBRARY)
	lcl (strcat dir "AutoLISP\\" dsp "\\Load")				;; DISCIPLINE FUNCTIONS
	net (strcat dir "DLL Loadout\\")						;; .DLL FILES (ACC)
	cch (strcat (getenv "LOCALAPPDATA") "\\ANS\\NetLoad\\")	;; .DLL CACHE (PER USER)
)
```

| Variable | Purpose | Note |
| --- | --- | --- |
| `glb` | Global LISP library | No trailing `\\` |
| `lcl` | Discipline LISP folder | No trailing `\\` |
| `net` | Shared .NET folder | **Must** end in `\\` |
| `cch` | Per-user .NET cache | **Must** end in `\\`; parent folders are created automatically if you keep the `%LOCALAPPDATA%\ANS` root, otherwise update the `vl-mkdir` list |

### Add a new discipline

1. Create `AutoLISP\<NEW_DISCIPLINE>\Load\Support\`.
2. Copy any existing `acaddoc.lsp` into it.
3. Set `(setq dsp "<NEW_DISCIPLINE>")`.
4. Point that discipline's users at the new `Support` folder.

---

## Security Model

Security is layered so each team can choose how strict to be.

### 1. Compiled code only

Only `.fas` files are loaded. Source must be reviewed and compiled through `XFAS`, which is restricted to approved users.

### 2. Trusted paths (`Load:TrustPath`)

On every run, the loader adds these **exact** folders to `TRUSTEDPATHS`, if they exist and aren't already listed:

- The folder containing `acaddoc.lsp`
- `AutoLISP\ANS\Global`
- `AutoLISP\<DISCIPLINE>\Load`
- `%LOCALAPPDATA%\ANS\NetLoad`

Sub-folder wildcards (`...`) are intentionally not used, so a file in a nested folder is not trusted by default. `DLL Loadout` does not need to be trusted because assemblies are loaded from the local cache.

### 3. `SECURELOAD` (configurable)

The reference `acaddoc.lsp` sets `SECURELOAD` to `0`. Change this value to match the level of security your team needs:

| Value | Behavior | Use when |
| --- | --- | --- |
| `0` | Loads all executables without warning. | Simplest rollout; relies on layers 1 and 2. |
| `1` | *(AutoCAD default)* Loads from trusted paths silently; prompts for anything else. | **Recommended.** Loader folders are already trusted, so users see no prompts for ANS tools. |
| `2` | Loads **only** from `TRUSTEDPATHS`; everything else is ignored. | Locked-down environments. |

To change it, edit the value in the `setvar` block:

```lisp
(if (/= (getvar "SECURELOAD") 1)
	(setvar "SECURELOAD" 1)
)
```

> [!WARNING]
> `SECURELOAD` applies to the whole AutoCAD session. At `0`, AutoCAD will also silently run any `acaddoc.lsp` (or other executable) placed beside a drawing a user opens, for example in a project folder received from outside the company. Since the loader now registers its own trusted paths, `1` gives the same seamless experience with this risk removed.

> [!TIP]
> Make the `Load`, `Global`, and `DLL Loadout` folders read-only for non-admin users so trusted folders can only be changed by the CAD admin team.

---

## Troubleshooting

| Symptom | Likely cause / fix |
| --- | --- |
| `...failed to load. Directory not found.` | Base path is wrong, or the cloud folder (e.g. ACC Docs) is not synced on this machine. Confirm the path exists in File Explorer. |
| No banner appears at all | The `Support` folder isn't on the Support File Search Path, or another `acaddoc.lsp` is found first. Check the order in `OPTIONS` → **Files**. |
| `no function definition: LOAD:SETSYSTEMVARIABLES` | `Load:SetSystemVariables` is expected to be defined in the Global library. Confirm the `.fas` that defines it is in `AutoLISP\ANS\Global`. |
| Security prompts for ANS tools | A loader folder isn't in `TRUSTEDPATHS`. Check that the folder exists, then run `LISP_LOAD` and inspect `TRUSTEDPATHS`. |
| A tool loads but no description prints | `Load:DescriptionLog` is still commented out in the source. Uncomment and recompile. |
| Updated `.dll` not picked up | Assemblies load once per session. Close **all** AutoCAD sessions and restart. |
| `...in use by another AutoCAD session...` | Another AutoCAD instance holds the cached `.dll`. Close all instances to pick up the update. |
| `Unable to load <name>.dll` | Assembly targets the wrong .NET/AutoCAD version, or depends on a missing `.dll`. Place dependencies in `DLL Loadout` too. |
| `XFAS`: permission message | Your `ONLINEUSERNAME` isn't in `usrs_list`. Contact the CAD admin. |
| `XFAS`: files fail to compile | Make sure VLIDE is open, and check the source for syntax errors by loading it in VLIDE first. |
| FAS loads on newer AutoCAD but not older versions | On AutoCAD 2021+, the `LISPSYS` setting affects the FAS format produced. Compile with a setting that matches the oldest AutoCAD version in use. |
| LISP changes don't appear | Users must open a new drawing or run `LISP_LOAD` after a `.fas` is updated. |

---

## Roadmap

- [x] .NET plugin support: cached `NETLOAD` of `.dll` files, once per session.
- [x] Automatic `TRUSTEDPATHS` registration.
- [ ] Move assembly load banners into each .NET plugin's `Initialize()` method.
- [ ] Single shared autoloader that reads the discipline from a config file or environment variable.
- [ ] Move the `XFAS` user allow-list to an external config file.

---

## Contributing

1. Create a feature branch from `main`.
2. Add or update `.lsp` source in the appropriate discipline or `ANS/Global` folder, following the ANS AutoLISP standards.
3. Include a `Load:DescriptionLog` line in every new command file.
4. Open a pull request for review. **Code is compiled and deployed only after approval.**

---

## Author

**Michael Shaffer** — Structural CAD Lead & AEC Solutions Architect, ANS Team

---

## License

The `XFAS` compiler (`CMP-Lisp_To_FAS_Compiler.lsp`) is distributed under the terms and conditions in its file header. It may be redistributed only with written consent from the author, without modification, and free of charge.

For all other contents, see the repository's `LICENSE` file.
