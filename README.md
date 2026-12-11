<h1 align="center">Nucleotide Tray</h1>
<p align="center"><strong>A system tray for your Lisp desktop.</strong></p>
<p align="center">Your applet icons, menus, and system status in one Nucleotide window.</p>
<p align="center"><a href="#get-started">Get started</a> · <a href="#hack-on-it-live">Hack on it live</a></p>

Open the dashboard for your tray icons, app menus, and a quick look at how
your machine is doing. Close it when you’re done. Your applets keep their
connection, and the dashboard stops sampling until you open it again.

## Why Nucleotide Tray?

- **A tray you can summon.** River handles the dashboard like any other
  window. Tile it, float it, or open it with a keybinding.
- **Your usual tray apps.** Reach Wi-Fi, Bluetooth, and software updates from
  their tray icons. Right-click an icon to open its app menu.
- **Part of your Lisp session.** The tray runs inside [Nucleotide][nucleotide].
  Connect with Slynk to inspect it, experiment, or profile the running code.

See CPU, memory, network traffic, and disk activity at a glance. Filter the
live process table or sort it by CPU, memory, PID, or command. The sidebar
keeps the calendar and world clocks in view.

![The dark Nucleotide dashboard with tray icons, system readings, and a process table](docs/dashboard.png)

*Dashboard shown with example data.*

## Get started

You’ll need Nucleotide on Linux, GTK 4 and its introspection typelibs, and
[cl-gtk4] plus `cl-gdk4` available to ASDF.

Place or link a checkout as `nucleotide-tray/` alongside your Nucleotide init
file, then add this to the init file.

```common-lisp
(load (merge-pathnames "nucleotide-tray/nucleotide.lisp" *load-truename*))
(bind "Super+Space D" open-nucleotide-tray :description "system dashboard")
(nucleotide-tray:start-tray)
```

Disable your previous tray host in session startup. On a config reload, Nucleotide
Tray takes over when the existing host exits. Press **Super+Space**, then **D**
to open the dashboard.

## Choose your world clocks

Set `nucleotide-tray:*world-clocks*` after loading the module. Each entry has
a label and an IANA time-zone name.

```common-lisp
(setf nucleotide-tray:*world-clocks*
      '(("Paris" "Europe/Paris")
        ("Tokyo" "Asia/Tokyo")))
```

Set it to `nil` to hide the world clocks.

## Hack on it live

From Nucleotide’s Slynk REPL, evaluate `(nucleotide-tray:open-dashboard)`.
The tray runs on the Lisp thread named `nucleotide-tray GTK`, which you can
select when sampling with `sb-sprof`.

## License

[GNU GPL v3 or later](LICENSE).

[nucleotide]: https://github.com/fmarl/nucleotide
[cl-gtk4]: https://github.com/bohonghuang/cl-gtk4
