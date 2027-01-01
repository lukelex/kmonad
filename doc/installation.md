# Install KMonad

[Linux](#linux) · [Windows](#windows) · [macOS](#macos) · [NixOS](#nixos) · [Other build options](#other-build-options)

KMonad runs in a terminal. You give it a text file describing what you'd like your keys to do. Let's get it running and change one key.

These instructions are for [lukelex/kmonad 0.9.0](https://github.com/lukelex/kmonad/releases/tag/0.9.0).
Linux x86_64 users can download a prebuilt executable or Arch package. Building from source with Stack downloads a Haskell compiler and dependencies on the first run.

Already have KMonad? Run `kmonad --version`. Distribution packages may install [upstream KMonad](https://github.com/kmonad/kmonad) instead. If you're using a packaged [KMonad Device Manager](https://github.com/lukelex/kmonad-device-manager), it includes its own copy. Installing a separate `kmonad` won't replace that one.

## Linux

On Arch Linux x86_64, install `kmonad-bin` directly from the release:

```sh
sudo pacman -U https://github.com/lukelex/kmonad/releases/download/0.9.0/kmonad-bin-0.9.0-1-x86_64.pkg.tar.zst
```

Other x86_64 Linux distributions can use the [static executable](https://github.com/lukelex/kmonad/releases/download/0.9.0/kmonad-0.9.0-linux-x86_64). Make it executable and put it on your `PATH` as `kmonad`. Both downloads have [SHA-256 checksums](https://github.com/lukelex/kmonad/releases/download/0.9.0/SHA256SUMS). Continue with [Find your keyboard](#find-your-keyboard).

### Build from source

Install [Git](https://git-scm.com/downloads), a C compiler, `make` and [Stack](https://docs.haskellstack.org/en/stable/install_and_upgrade/). On Debian or Ubuntu the build tools are in `build-essential`. Open a terminal in a folder where you'd like to keep the source.

```sh
git clone --branch 0.9.0 https://github.com/lukelex/kmonad.git
cd kmonad
stack install
export PATH="$(stack path --local-bin):$PATH"
kmonad --version
```

The `export` applies to this terminal. Add the directory printed by `stack path --local-bin` to your shell's `PATH` to use it in new terminals too.

### Find your keyboard

```sh
ls -l /dev/input/by-id/*-event-kbd
ls -l /dev/input/by-path/*-event-kbd
```

One of those lists may be empty. Try `by-path` for a built-in keyboard. For a USB keyboard, see which entry disappears when you unplug it. Keep the full path ending in `event-kbd` for your configuration. The `event` number it points to can change after a reboot.

### Give KMonad access

KMonad needs to read that keyboard and write to `/dev/uinput` to create a virtual keyboard. Try these checks as your regular user, replacing the example path:

```sh
test -r /dev/input/by-id/usb-example-event-kbd && echo "Can read keyboard"
test -w /dev/uinput && echo "Can create virtual keyboard"
```

If you see both messages, [remap your first key](https://github.com/lukelex/kmonad/wiki/Setup). Otherwise check the device owners with `ls -lL` and your groups with `id -nG`. If `/dev/uinput` is missing, try `sudo modprobe uinput`.

On systems using udev where `input` owns the keyboard, one option is to grant access through system groups. **Members can read keystrokes from other devices and inject input.** Only grant this to trusted accounts. Skip group creation if your distribution already provides a `uinput` system group.

```sh
sudo groupadd --system uinput
sudo usermod -aG input,uinput "$USER"
```

If the distribution doesn't supply a rule, put this line in `/etc/udev/rules.d/70-kmonad.rules`:

```text
KERNEL=="uinput", MODE="0660", GROUP="uinput", OPTIONS+="static_node=uinput"
```

On systemd 258 and later, udev ignores `GROUP` assignments to regular user groups. Check that `uinput` is a system group. Reboot to apply the rule and group changes, load `uinput` again if needed, then repeat the two checks.

**Next:** [Remap your first key](https://github.com/lukelex/kmonad/wiki/Setup#linux).

## Windows

Install [Git for Windows](https://git-scm.com/downloads/win) and [Stack](https://docs.haskellstack.org/en/stable/install_and_upgrade/). Open a new PowerShell window and run:

```powershell
git clone --branch 0.9.0 https://github.com/lukelex/kmonad.git
cd kmonad
stack install
$env:Path = "$(stack path --local-bin);$env:Path"
kmonad.exe --version
```

Stack handles the compiler and MSYS2 setup. The `Path` change lasts for this window. For future sessions, add the folder printed by `stack path --local-bin` to your user `Path` or use the full path to `kmonad.exe`.

Keep PowerShell open. Double-clicking the executable won't give you a configuration window. Windows uses one keyboard hook across devices, so the same mapping applies to both your laptop and USB keyboard.

For the experimental Windows hardware probe, see [device-specific suppression](windows-device-isolation.md) (unreleased). KMonad bundles no per-device driver.

**Next:** [Remap your first key](https://github.com/lukelex/kmonad/wiki/Setup#windows).

## macOS

KMonad needs a driver to send keys back to macOS. This release pins [Karabiner DriverKit 6.8.0](https://github.com/pqrs-org/Karabiner-DriverKit-VirtualHIDDevice/tree/v6.8.0), whose supported systems are macOS 13, 14, 15 and 26 on Intel and Apple silicon. That's the driver's list. See the [release notes](https://github.com/lukelex/kmonad/releases/tag/0.9.0) for verification details.

Install the Xcode Command Line Tools (`xcode-select --install`) and [Stack](https://docs.haskellstack.org/en/stable/install_and_upgrade/) (`brew install haskell-stack` if you use Homebrew). Once the tools finish installing, open Terminal:

```sh
git clone --branch 0.9.0 --recurse-submodules https://github.com/lukelex/kmonad.git
cd kmonad
stack install --flag kmonad:dext
export PATH="$(stack path --local-bin):$PATH"
kmonad --version
make -C c_src/mac
./c_src/mac/list-keyboards
```

If you already cloned the repository, run `git submodule update --init --recursive` from the checkout before building. Save your keyboard's product name or registry ID from the last command. Reconnecting can change that ID.

### Installing the dext

The `dext` is the DriverKit system extension. If you already use Karabiner-Elements, check which driver it manages before changing it. Avoid replacing a working shared driver blindly.

From the checkout, open the signed package, finish the installer and activate the extension:

```sh
open c_src/mac/Karabiner-DriverKit-VirtualHIDDevice/dist/Karabiner-DriverKit-VirtualHIDDevice-6.8.0.pkg
```

```sh
/Applications/.Karabiner-VirtualHIDDevice-Manager.app/Contents/MacOS/Karabiner-VirtualHIDDevice-Manager activate
```

Approve the extension if macOS asks. In **System Settings → Privacy & Security → Input Monitoring**, allow the terminal or app launching KMonad, then reopen it. Mouse actions may also require Accessibility permission.

### Starting the dext daemon

The driver needs a background process. If it's already running, skip this step. Otherwise run this in a separate terminal and leave it open:

```sh
sudo '/Library/Application Support/org.pqrs/Karabiner-DriverKit-VirtualHIDDevice/Applications/Karabiner-VirtualHIDDevice-Daemon.app/Contents/MacOS/Karabiner-VirtualHIDDevice-Daemon'
```

The driver accepts input only from privileged clients. Run the actual keyboard session with `sudo` using a trusted binary and configuration. Build and check the file as your regular user. The configuration still says `output (kext)` when built with `dext`.

**Next:** [Remap your first key](https://github.com/lukelex/kmonad/wiki/Setup#macos). If you reopened Terminal, restore the `PATH` line above from the checkout first.

### Legacy Macs

The separate `stack install --flag kmonad:kext` build targets the [legacy driver](https://github.com/pqrs-org/Karabiner-VirtualHIDDevice/tree/31c06975c82996fdb12f6298113015cb5c4c453d) for macOS 10.12–10.15. Follow that driver's instructions if maintaining an existing installation. We haven't verified this release on those systems.

## NixOS

To use this fork's module, add the following input to your system flake:

```nix
inputs.kmonad.url = "github:lukelex/kmonad/0.9.0?dir=nix";
```

Include `kmonad` in your `outputs` arguments and `kmonad.nixosModules.default` in your host's `modules` list. It supplies the fork's package and module. In your host configuration, replace the [device path](#find-your-keyboard) below:

```nix
services.kmonad = {
  enable = true;
  keyboards.laptop = {
    device = "/dev/input/by-path/your-keyboard-event-kbd";
    defcfg.enable = true;
    defcfg.fallthrough = true;
    config = ''
      (defsrc caps)
      (deflayer base esc)
    '';
  };
};
```

Test with your usual `nixos-rebuild test` invocation first. The [module](https://github.com/lukelex/kmonad/blob/0.9.0/nix/nixos-module.nix) generates `defcfg`, checks the file, sets up access for the service and starts it when the keyboard appears. Check `systemctl status kmonad-laptop.service`. To stop it, run `sudo systemctl stop kmonad-laptop.path kmonad-laptop.service`.

Open a menu and tap Caps Lock. If it closes, [build your layout](https://github.com/lukelex/kmonad/wiki/Build-your-layout) by editing `config` and rebuilding. Keep just one `defcfg` and one process per keyboard.

## Other build options

Use any one of these from the root of the fork's checkout. Check the resulting executable with `--version`, then follow the device setup above.

### Nix

With flakes enabled on Linux or macOS:

```sh
nix build "git+file://$PWD?dir=nix&submodules=1"
./result/bin/kmonad --version
```

The [flake](https://github.com/lukelex/kmonad/blob/0.9.0/nix/flake.nix) supports x86_64 and aarch64 on both systems. On macOS, initialize submodules first. It selects `dext`; you still need to activate the driver. Use `nix develop "git+file://$PWD?dir=nix&submodules=1"` for a development shell.

### Cabal

With GHC and Cabal installed, run `cabal update`, then `cabal build exe:kmonad` and `cabal list-bin exe:kmonad` to locate the executable. On macOS pass `-fdext` to both build and lookup after fetching submodules.

### Docker on Linux

The [Linux CI image](https://github.com/lukelex/kmonad/blob/0.9.0/ci/Dockerfile.linux) builds a static executable. Run it on the host. The root `Dockerfile` is for development.

```sh
docker build -t kmonad-builder -f ci/Dockerfile.linux .
mkdir -p output
docker run --rm -v "$PWD/output:/host" kmonad-builder bash -c 'cp /output/kmonad /host/'
./output/kmonad --version
```

[Check your version](https://github.com/lukelex/kmonad/wiki/Versions) · [Try one key](https://github.com/lukelex/kmonad/wiki/Setup) · [Troubleshoot](https://github.com/lukelex/kmonad/wiki/Troubleshooting)
