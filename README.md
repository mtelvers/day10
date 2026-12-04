# day10

A tool for health-checking and CI-testing OCaml packages from the opam repository.

Packages are build inside inside lightweight containers (runc on Linux, jails on FreeBSD, containerd on Windows). opam packages are built in isolation and subsequently merged to from a switch with the given packages. Caching each build as a layer for efficient incremental rebuilds.

## Building

```
opam install . --deps-only
dune build @install
```

Or with Docker:

```
docker build -t day10 .
```

## Usage

### Health-check a package

```
day10 health-check --cache-dir /path/to/cache --opam-repository /path/to/opam-repository 0install.2.18
```

### Health-check multiple packages

Create a JSON file (`packages.json`) containing `{"packages":["pkg1.v1","pkg2.v2",...]}`, then:

```
day10 health-check --cache-dir /path/to/cache --opam-repository /path/to/opam-repository @packages.json
```

Use `--fork N` to build packages in parallel with N worker processes.

### Build and test a local project

```
day10 build --with-test --cache-dir /path/to/cache --opam-repository /path/to/opam-repository /path/to/project @install @runtest
```

This is what OCaml-CI runs.  The project's `pin-depends` (git sources only) are
resolved on the host and built as ordinary layers.  Add `--dry-run --log` to
print the solution as a graph without building any layers (a missing base is
still built).

### List available packages

```
day10 list --opam-repository /path/to/opam-repository
```

Add `--all-versions` to list every version rather than just the latest.

### Common options

| Option | Description |
|---|---|
| `--cache-dir DIR` | Directory for build layer cache (required) |
| `--opam-repository DIR` | Path to opam repository (required, repeatable) |
| `--ocaml-version VERSION` | OCaml compiler version (default `ocaml.5.3.0`) |
| `--json FILE` | Write results as JSON |
| `--md FILE` | Write results as Markdown |
| `--dot FILE` | Write dependency graph in Graphviz DOT format |
| `--tag TAG` | Import built layers into Docker with the given tag |
| `--with-test` | Enable test dependencies |
| `--dry-run` | Check if layers exist without building |
| `--log` | Print build logs to stdout |
| `--fork N` | Run N builds in parallel |

## Platform setup

### Linux

Linux builds use **runc** to run each package build in an OCI container with an overlay filesystem. The base layer is a Debian image built with Docker.

#### Prerequisites

- Docker (for building the base layer)
- runc
- sudo access (for overlay mounts and runc invocation)
- `overlay` kernel module must be loaded

#### Install Docker and runc

On Debian/Ubuntu:

```
apt install docker.io runc
```

Your user must have permission to access the Docker daemon.

#### Clone the opam repository

```
git clone https://github.com/ocaml/opam-repository /home/mtelvers/opam-repository
```

#### Build and run



```
opam install . --deps-only
dune build @install
./_build/install/default/bin/day10 health-check \
  --cache-dir /home/mtelvers/cache \
  --opam-repository /home/mtelvers/opam-repository \
  0install.2.18
```

The first run builds a base Debian container image via Docker, exports it as a root filesystem, and caches it. Subsequent runs reuse the cached base layer. **NOTE:** The `--cache-dir` path must be an absolute path.

To run batch health-checks:

```
make -j$(nproc) all
```

### FreeBSD

FreeBSD builds use **jails** with nullfs and unionfs mounts for filesystem layering. The base layer is the host's own release of FreeBSD, unpacked from its base.txz and brought up to date with `freebsd-update`.

#### Clone the opam repository

```
git clone https://github.com/ocaml/opam-repository /home/mtelvers/opam-repository
```

#### Build and run

```
opam install . --deps-only
dune build @install
./_build/install/default/bin/day10 health-check \
  --cache-dir /home/mtelvers/cache \
  --opam-repository /home/mtelvers/opam-repository \
  0install.2.18
```

The first run downloads the base system of the host's own FreeBSD release, brings it up to date, installs opam and day10-install into the jail, creates an opam user, and caches the result as the base layer.

### Windows

Windows builds use **containerd** with Windows containers.

#### Remove Windows Defender

```
dism /online /disable-feature /featurename:Windows-Defender /remove /norestart
```

#### Install OpenSSH and configure (Windows Server 2022 only)

```
curl.exe -L https://github.com/PowerShell/Win32-OpenSSH/releases/download/v9.2.2.0p1-Beta/OpenSSH-Win64-v9.2.2.0.msi -o openssh-win64.msi
start /wait msiexec /q /norestart /i openssh-win64.msi
copy id_ed25519.pub c:\programdata\ssh\administrators_authorized_keys
netsh advfirewall firewall set rule name="OpenSSH SSH Server Preview (sshd)" new profile=any enable=yes
```

On Windows Server 2025, SSHD is already installed, but not enabled.

```
sc config sshd start=auto
net start sshd
copy id_ed25519.pub c:\programdata\ssh\administrators_authorized_keys
netsh advfirewall firewall set rule name="OpenSSH SSH Server (sshd)" new profile=any enable=yes
```

#### Install Git and ensure you restart your shell before continuing

```
curl.exe -L https://github.com/git-for-windows/git/releases/download/v2.50.0.windows.1/Git-2.50.0-64-bit.exe -o c:\windows\temp\git.exe
start /wait c:\windows\temp\git.exe /VERYSILENT /NORESTART /NOCANCEL /SP- /CLOSEAPPLICATIONS /RESTARTAPPLICATIONS /TASKS="addtopath"
```

#### Install Containerd

On the last line select `ltsc2025` if using Windows Server 2025.

```
curl.exe https://raw.githubusercontent.com/microsoft/Windows-Containers/refs/heads/Main/helpful_tools/Install-ContainerdRuntime/install-containerd-runtime.ps1 -o install-containerd-runtime.ps1
Set-ExecutionPolicy Bypass
.\install-containerd-runtime.ps1 -ContainerDVersion 2.1.3 -WinCNIVersion 0.3.1 -ExternalNetAdapter Ethernet -ContainerBaseImage mcr.microsoft.com/windows/servercore:ltsc2022
```

Create `C:\Program Files\containerd\cni\conf\0-containerd-nat.conf` containing:

```json
{
    "cniVersion": "0.3.0",
    "name": "nat",
    "type": "nat",
    "master": "Ethernet",
    "ipam": {
        "subnet": "172.20.0.0/16",
        "routes": [
            {
                "gateway": "172.20.0.1"
            }
        ]
    },
    "capabilities": {
        "portMappings": true,
        "dns": true
    }
}
```

#### Build and install wclayer

day10 fills a container's filesystem on the host before the container starts,
and reads the result back after it stops, with hcsshim's `wclayer`.  hcsshim
publishes no binaries, and v0.15.0 needs Go 1.26.8 or later.

```
curl.exe -L https://go.dev/dl/go1.26.8.windows-amd64.zip -o c:\windows\temp\go.zip
powershell -command "Expand-Archive c:\windows\temp\go.zip c:\go1.26.8"
git clone --depth 1 --branch v0.15.0 https://github.com/microsoft/hcsshim c:\hcsshim
cd c:\hcsshim
set GOTOOLCHAIN=local
c:\go1.26.8\go\bin\go.exe build -buildvcs=false -o c:\windows\system32\wclayer.exe ./cmd/wclayer
```

The `wclayer` role in the Windows worker playbook does the same.

#### Install opam

```
curl.exe -L https://github.com/ocaml/opam/releases/download/2.3.0/opam-2.3.0-x86_64-windows.exe -o c:\windows\opam.exe
opam init -y
```

#### Download and build mtelvers/hcn-namespace

Installed into the switch, so that it is on the PATH `opam env` sets, next to
the mingw directory holding the libffi DLL it loads.

```
git clone https://github.com/mtelvers/hcn-namespace
cd hcn-namespace
opam install .
```

#### Build this project

```
git clone https://github.com/mtelvers/day10
cd day10
opam install . --deps-only
for /f "tokens=*" %i in ('opam env') do @%i
dune build
```

#### Run

Only `health-check` is supported on Windows: `build`, `exec` and `ci` need the
project's sources mounted into the container, which the Windows backend does
not do yet.  Run it from a shell where `opam env` has been applied, which is
what puts `hcn-namespace` on the PATH.

```
git clone http://github.com/ocaml/opam-repository c:\opam-repository
mkdir d:\cache
for /f "tokens=*" %i in ('opam env') do @%i
_build\install\default\bin\day10.exe health-check --cache-dir d:\cache --opam-repository c:\opam-repository 0install.2.18
```

The first run builds the base: it downloads opam and day10-install into the
container, runs `opam init` with opam's own Cygwin, and caches the result as
the `base` of a platform named `cygwin-<version>-x86_64`.

A build never runs on a bind mount, where Windows cannot run a program through
a relative symlink, nor remove or replace a file in use.  day10 prepares a
containerd snapshot, mounts it on the host with `wclayer`, and copies the
layers in; the container then runs on it with no mounts at all, and day10
mounts it again afterwards to copy out what the build wrote.  day10 must run
as an administrator.

With `--os-distribution msys2` the base unpacks an MSYS2 release into opam's
root and points `opam init` at it instead, so depexts come from pacman and
`os-distribution` is `msys2` to the solver; that platform is named
`msys2-<version>-x86_64`.
