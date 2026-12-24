<!-- Text of the GitHub release, to rewrite for each one. release.yml replaces
@VERSION@, @TAG@ and @URL@ (the download address of the files). -->
**Beta version of GeneWeb 7.1**, for everyone: it is the version to install today, and the last one before the release candidate. Please [report](https://github.com/geneweb/geneweb/issues) what does not work.

> [!WARNING]
> **Is your GeneWeb open to the Internet? Update it now.** In all the former versions, a visitor could take over the session of a wizard or read files of the server. If yours was built from `master` between 6 September and 23 December 2026, also change the passwords and delete `cnt/gwd_secret_salt.txt`. A GeneWeb used only at home is not concerned. [Details](https://github.com/geneweb/geneweb/blob/@TAG@/CHANGES.md#security)

## Before you update

The format of the bases changes: an old base must be rebuilt, otherwise it is read-only (7.x) or refused (6.x and before).

1. With your **present** version, export each base to a `.gw` file and keep it: it is also your backup.
2. Install this version.
3. In `gwsetup`, create the base again from the `.gw` file.

The images and the `.gwf` file of a base are not in its `.gw` file: copy them too if the folder of the bases changes. An older version cannot read a rebuilt base.

## What is new since 7.1.0-beta2

- **Forms**: events, witnesses, children and titles are added, moved and removed without reloading the page; existing persons are chosen from a list; many keyboard shortcuts. "The base has changed" no longer makes you lose what you typed.
- **Places**: the communes of France, former ones included, are suggested and checked (`datalist_communes_fr=1` in the `.gwf` file); the subplace has its own field.
- **Witnesses** may carry a note, as on Geneanet, and godparents are now witnesses of the baptism.
- **New events**: private and civil baptism, civil marriage, adoption, exhumation, urn deposit, scattering of ashes.
- **Images**: drop them on the page or paste them.
- **Checking a base**: report of the anomalies, vital status of the relatives, spellings to group, dictionaries edited in place.
- **Searching**: a new search in all the notes, compound surnames found by any part, a new page of the persons and surnames by place.
- **Fanchart**: ten generations, spouses and children of the central person, printing from A4 to A0.
- **gwsetup** is redesigned and shows the progress of its operations.
- **Windows and macOS installers**.

## For the administrators of a server

- Behind a reverse proxy on another machine or container, start `gwd` with `--trusted-proxy <address>`: otherwise ten failed logins block everybody for 15 minutes.
- `--allowed-address` and the `.xcl` file take addresses, no longer host names.
- The name of a base may only hold unaccented letters, digits and `-`.
- In CGI mode, the directory `cnt` must be writable by the web server.
- New: login by OpenID Connect.

Everything else is in [CHANGES.md](https://github.com/geneweb/geneweb/blob/@TAG@/CHANGES.md).

## Download

| | Installer | Archive |
|---|---|---|
| **Windows** (64-bit) | [setup.exe](@URL@/geneweb-@VERSION@-windows-setup.exe) | [zip](@URL@/geneweb-@VERSION@-windows.zip) |
| **macOS**, Apple Silicon | [dmg](@URL@/geneweb-@VERSION@-macos-arm64.dmg) | [zip](@URL@/geneweb-@VERSION@-macos-arm64.zip) |
| **macOS**, Intel | [dmg](@URL@/geneweb-@VERSION@-macos-intel.dmg) | [zip](@URL@/geneweb-@VERSION@-macos-intel.zip) |
| **Linux** (x86-64, glibc 2.35 or later) | | [zip](@URL@/geneweb-@VERSION@-linux.zip) |
| **Docker** (x86-64, arm64) | | `ghcr.io/a2line/geneweb:@VERSION@`, [example of docker-compose.yml](https://github.com/geneweb/geneweb/blob/@TAG@/docker/docker-compose.yml) |

- The files are not signed, so Windows and macOS warn at the first start. On macOS, `GeneWeb_install.command` in the DMG installs GeneWeb without this warning.
- The archives need the GMP library on Linux (`sudo apt-get install libgmp10`) and on macOS (`brew install gmp`).

[Documentation](https://geneweb.tuxfamily.org/wiki/GeneWeb)
