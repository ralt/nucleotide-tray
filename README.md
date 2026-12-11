<h1 align="center">Nucleotide Tray</h1>
<p align="center"><strong>A system tray that lives on your desktop.</strong></p>
<p align="center">Tray apps, volume and battery, live processes, and world clocks on a monitor of your choice.</p>
<p align="center"><a href="#install">Install</a> · <a href="#make-it-yours">Make it yours</a></p>

The dashboard lives on the desktop background and reserves no screen space.
Windows can use the entire monitor. Move or close them to reveal the tray,
system activity, and clocks.

![Dashboard with network, Bluetooth, package updates, volume, and battery in the upper-right corner, above system activity and world clocks](docs/dashboard.png)

*Dashboard shown with example data.*

- **Tray apps.** Reach Wi-Fi, Bluetooth, and software updates from their tray
  icons. The parcel icon shows a download arrow when updates are available.
  Right-click a tray app for its menu.
- **Volume and battery.** In the upper-right corner, scroll over the speaker or
  its percentage to adjust the volume in 5% steps. Left-click to toggle mute.
  Hover over the battery for charging status and estimated time when available.
- **See what your system is doing.** CPU and memory readings sit alongside
  network and disk activity graphs, above a sortable process table.
- **Part of your Lisp desktop.** The dashboard runs inside [Nucleotide] and
  draws directly on a Wayland background layer.

## Install

Requires Nucleotide on Linux with River. Install the system libraries and tray
icons for your distribution.

**Debian and Ubuntu**

```sh
sudo apt install libcairo2 libgdk-pixbuf-2.0-0 libgirepository-1.0-1 \
  gir1.2-glib-2.0 librsvg2-common adwaita-icon-theme
```

**Fedora**

```sh
sudo dnf install cairo glib2 gobject-introspection gdk-pixbuf2 adwaita-icon-theme
```

The volume indicator uses `wpctl` from the `wireplumber` package. The battery
indicator uses the `upower` service and appears when it reports a battery.

With [Quicklisp] loaded in Nucleotide, clone the repository into its
`local-projects` directory.

```sh
git clone https://github.com/ralt/nucleotide-tray.git ~/quicklisp/local-projects/nucleotide-tray
```

Add this to your Nucleotide init file and disable your previous tray in session startup.

```common-lisp
(ql:quickload "nucleotide-tray")
(nucleotide-tray:start-tray)
```

> **Tip for single-monitor setups.** The tray sits behind your windows.
> Switch to an empty workspace to see it. With Nucleotide’s default bindings,
> press `Super+2` if workspace 2 is empty, or choose another with `Super+1`
> through `Super+9`. Switch back to return to your windows.

## Make it yours

Set these variables after loading the module. The output can be a Wayland
output name or monitor model. `nil` uses the first available output. Each
world clock has a label and an IANA time-zone name. The refresh delay controls
how often activity is sampled and takes a positive whole number of seconds.
It defaults to 10 seconds.

```common-lisp
(setf nucleotide-tray:*background-output* "eDP-1"
      nucleotide-tray:*refresh-delay* 5
      nucleotide-tray:*world-clocks* '(("Paris" "Europe/Paris")
                                      ("Tokyo" "Asia/Tokyo")))
```

Set `nucleotide-tray:*world-clocks*` to `nil` to hide the list. You can
change these settings from Nucleotide’s Sly REPL. To profile the renderer,
select the `nucleotide-tray Wayland` Lisp thread with `sb-sprof`.

## License

[GNU GPL v3 or later](LICENSE).

[Nucleotide]: https://github.com/fmarl/nucleotide
[Quicklisp]: https://www.quicklisp.org/beta/
