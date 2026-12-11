<h1 align="center">Nucleotide Tray</h1>
<p align="center"><strong>A system tray that lives on your desktop.</strong></p>
<p align="center">Tray icons, live processes, and world clocks on a monitor of your choice.</p>
<p align="center"><a href="#get-started">Get started</a> · <a href="#make-it-yours">Make it yours</a></p>

Give a monitor a useful background. Open your app menus, check system activity,
or sort running processes with a click.

![A dark Wayland desktop with a system tray, live readings, a process table, and world clocks](docs/dashboard.png)

*Dashboard shown with example data.*

- **Your usual tray apps.** Reach Wi-Fi, Bluetooth, and software updates from
  their tray icons. Right-click for app menus.
- **See what your system is doing.** CPU and memory readings sit alongside
  network and disk activity graphs, above a sortable process table.
- **Part of your Lisp desktop.** The dashboard runs inside [Nucleotide] and
  draws directly on a Wayland background layer.

## Why a desktop layer?

I usually keep one monitor clear so the tray, clocks, and system activity are
always a glance away. When I move a window there, it’s usually temporary. I want
that window to have the whole monitor, including the strip a status bar would
reserve. The dashboard lives on the background layer, so it’s already there
when I need it and comes back into view as soon as I move or close the window.
It stays out of Nucleotide’s window layout and leaves the full workspace
available.

## Get started

You’ll need Nucleotide on Linux with River’s layer-shell support, Cairo, GLib,
and GdkPixbuf. Make the `wayflan-client`, `cl-cairo2`, and
`cl-glib` systems available to ASDF.

Place or link a checkout as `nucleotide-tray/` alongside your Nucleotide init
file, then add this to the init file.

```common-lisp
(load (merge-pathnames "nucleotide-tray/nucleotide.lisp" *load-truename*))
(nucleotide-tray:start-tray)
```

Disable your previous system tray in session startup. With Nucleotide Tray
running, click the dashboard directly on the desktop to use it.

> **Tip for single-monitor setups.** Switch to an empty workspace to uncover
> the tray. With Nucleotide’s default bindings, press `Super+2` if workspace 2
> is empty, or pick another with `Super+1` through `Super+9`. Press your
> original workspace’s shortcut to return to your windows.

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
