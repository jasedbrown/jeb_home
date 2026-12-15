# jasobrown dotfiles 

Welcome to the next reincarnation of my home files/configuration management.
If I'm writing this, it means I've hit linux config bankrupcy once again ...
This time, I'm basing things on the new-fangled "dotfiles" trend - it seems sane
and reproducable, and is predicated on the [XDG base directory spec](https://specifications.freedesktop.org/basedir-spec/latest/)

I'm also trying out arch linux, cuz clearly I have a lot of free time :shrug:
Thus, this repo has install scripts for both pop!_os and arch linux. It is
hoped the scripts are idempotent to be rerun after each update (I'm not sure
how achievable that is in practice, but that's the hope).

## Global npm applications

Global npm command-line applications are listed in `npm/packages.txt`. Running
`./scripts/install.sh` installs missing entries and updates listed packages to
their latest versions. Add one npm package name per line, for example:

```text
@informalsystems/quint
typescript
```

To update only these applications, run:

```sh
./npm/install.sh
```

## arch linux install

1. new system - [helpful steps](https://linuxiac.com/arch-linux-install/)
instead of kde, `pacman -S sddm hyprland wofi firefox git networkmanager alacritty`

2. install [paru](https://github.com/Morganamilo/paru) - it helps instal AUR packages
requires a pacman-installed rust, so your user-level rustup install won't work :facepalm:

3. system76 drivers - [docs](https://support.system76.com/articles/system76-driver/#arch---using-an-aur-helper)
after paru is installed, this is reasonably easy (just downloads more rust :shrug:)

## pop!_os install

Apparently I couldn't give up on this, so I asked Claude to help translate the arch stuffs for pop!,
as well as incorporating my old setup scripts.

## macOS install

The macOS setup keeps the same XDG-oriented layout used on Linux:

* `config/` is stowed into `~/.config`
* `local/` is stowed into `~/.local`
* `home/` is stowed into `~`

Install Homebrew first, then run:

```sh
./macos/install.sh
```

The macOS package list lives in `macos/Brewfile`. Emacs uses the prebuilt
`emacs-plus-app` cask for native compilation support, even though I still run
it from the terminal via `emacs -nw` or `ec` (`local/bin/ec`, a per-project
emacsclient daemon wrapper).

## random notes/links
useful stuff

* taking [screenshots](https://itsfoss.com/taking-screenshots-hyprland) via [grimblast](https://github.com/hyprwm/contrib/blob/main/grimblast/grimblast)

* wifi: networkmanager's `nmcli`
** `nmcli device wifi list` - to list all wifi networks
** `nmcli device wifi connect _SSID_ password _pw_` to connect to a network
** `nmtui` is a TUI that, while slightly clunky, seemed to help out in a pinch when trying to create a new connection.

NOTE: you can also use `impala` TUI; need `iwd` running as systemd service. I found interconnectivity problems with this, so I bailed on it.

* printing (cups/avavhi)
** `lp document.pdf` to print
** `lpstat -p -d` list printers
** `lpoptions -p <printer name> -o sides=two-sided-long-edge` - sert default to double-sided

* scanning
** `sane` - utility ti scan from CLI
** `simple-scan` - simple GUI that uses `sane`

* bluetooth
** use `bluetoothctl` to discover and pair other devices.
** `list`, `pair`, and `connect` are the commands you want to use

* Japanese language input
** IME: input method editor. Use `mozc`
** IMF: input method framework, allows you to switch IMEs. Use `fcitx5`
*** `fcitx5` seems to get added to the XDG autostart group, no config in hyprland is required.
*** use `fcitx5-configtool` to install a Japaneses keyboard
** `fcitx5-remote -t` will turn it on and off.
