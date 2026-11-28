# timebox

Timeboxing for the terminal. A box is one task with a time limit: start one, get to work, and a sound plays when the time is up.

```sh
timebox start 25m write the report
timebox stop
```

A small daemon keeps time in the background, so `timebox start` returns at once and the box keeps running after you close the terminal. One box at a time, no tracking, no history.

## Install

On Fedora, from COPR:

```sh
sudo dnf copr enable aldemeery/timebox
sudo dnf install timebox
```

### From source

You need GHC and cabal (for example from [ghcup](https://www.haskell.org/ghcup/)), PipeWire's `pw-play`, and the freedesktop sound theme.

```sh
cabal install exe:timebox --installdir ~/.local/bin --install-method=copy
mkdir -p ~/.config/systemd/user
cp systemd/timebox.service ~/.config/systemd/user/
systemctl --user daemon-reload
install -Dm644 man/timebox.1 ~/.local/share/man/man1/timebox.1
```

## Usage

Start the daemon:

```sh
systemctl --user start timebox
```

To have it start every time you log in, enable it once with `systemctl --user enable --now timebox`.

Then:

```sh
timebox start 25m write the report   # quotes are optional
timebox start 90s tea
timebox stop                         # ends the box early, without the sound
```

Durations are made of hours, minutes and seconds, like `90s`, `25m`, `2h` or `2h13m`, up to 24 hours. Only one box runs at a time, so stop it before starting another.

### In your shell prompt

While a box runs, `$XDG_RUNTIME_DIR/timebox/current` holds one line: the deadline in epoch seconds, then the task. For example, in bash or zsh:

```sh
if read -r end task < "$XDG_RUNTIME_DIR/timebox/current" 2>/dev/null; then
  echo "$task: $(( (end - $(date +%s) + 59) / 60 ))m left"
fi
```

### Logs

```sh
journalctl --user -u timebox
```

## License

BSD-3-Clause. See [LICENSE](LICENSE).
