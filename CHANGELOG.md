# 7.4.7

## Fixes & Performance

* Make X11 error logs readable: name the error and request (e.g. `BadWindow`
  from `X_GetProperty`) instead of dumping the raw `ErrorEvent`, and log the
  unavoidable `BadWindow`/`BadDrawable` errors from windows destroyed
  mid-request at DEBUG instead of WARNING (#549).

# 7.4.6

## Fixes & Performance

* Fix workspace and tray icons occasionally disappearing on rapid workspace
  switches until a sibling widget (such as the clock) triggers a relayout
  (#709). Requires `gtk-scaling-image >= 0.1.0.2`, which avoids clobbering
  size requests to 1px before initial layout and defers `size-allocate`
  size-request updates to a GLib idle callback.
* Eagerly release `GtkIconInfo` objects and skip redundant icon reloads when
  the icon name is unchanged in the Battery and NetworkManager widgets.
* Fix `Graph` `MVar` history accumulation space leak and remove a redundant
  `drawBorder` pass on every graph redraw; keep `VerticalBar` state strict
  and avoid per-frame `MVar` writes once bootstrapped.
* Require refreshed companion packages with off-heap memory and performance
  fixes:
  * `gtk-scaling-image >= 0.1.0.2` (disappearing icon fix and eager pixbuf release)
  * `gtk-strut >= 0.1.4.2` (free temporary strut C array in `setStrut`)
  * `xdg-desktop-entry >= 0.1.1.8` (deduplicated directory scan, faster `Text` parsing, strict indexing)
  * `gtk-sni-tray >= 0.2.1.6` (eager `GBytes`/`GtkIconInfo`/`GdkPixbuf` release, scaled file loading, widget destruction on removal)

# 7.4.5

## Fixes

* Fix severe window-icon memory growth on X11 when desktop-entry or theme icon
  lookups fail and fall back to EWMH icons (#709):
  * Eagerly release raw X11 property buffers (`XFree`), `GtkIconInfo` objects,
    and temporary full-resolution pixbufs instead of leaving large off-heap C
    allocations waiting for GHC garbage collection (especially under `-I0`).
  * Scale EWMH, desktop-entry file, and unthemed pixmap icons down to the
    requested icon size before caching, and build EWMH pixbufs via `GBytes`
    instead of leaking destroy-callback `FunPtr`s.
  * Cache missing desktop-entry and icon-theme lookups (invalidated on icon
    theme or desktop-entry cache updates) while keeping EWMH lookups
    positive-only, and prune EWMH cache entries for closed windows.
  * Refresh only the affected window when `_NET_WM_ICON` changes instead of
    forcing every workspace icon to refresh on every X11 event, and populate
    the `Windows` widget popup menu lazily on show.
* Support Hyprland 0.57, which identifies workspaces by `address` and only
  reports `id` for numbered workspaces. A single named workspace previously
  failed to decode and emptied the workspaces widget (#705).
* Correct the battery charging/discharging state using observed energy
  changes. Some USB-PD controllers report charging while the battery is
  actually supplying a power deficit.

# 7.4.4

## Fixes

* Disable idle garbage collections for the packaged executable and standalone
  Taffybar example, matching the Dyre launcher. This avoids repeated full heap
  collections and excessive CPU use when the bar has little work to do.
* Document the runtime setting for custom compiled configurations.

# 7.4.3

## Fixes

* Load icons that live only in `share/pixmaps` (for example VS Code and
  Joplin) by name. GTK's `iconThemeHasIcon` ignores these unthemed icons, so
  they previously missed the theme lookup, logged
  `Failed to load icon from filepath ...` on every workspace refresh, and
  showed no icon on Hyprland (#607).
* Icon names from desktop entries are only loaded as files when they are
  absolute paths.

# 7.4.2

## Packaging

* Widen dependency bounds to allow `aeson 2.3`, `containers 0.8`, and
  `template-haskell 2.24` (#700). Thanks to @Vekhir.

# 7.4.1

## Fixes

* Show empty workspaces in the default workspaces widget again, as before
  5.2.0 (#698). Special workspaces remain hidden. Set
  `showWorkspaceFn = \ws -> hideEmpty ws && not (workspaceIsSpecial ws)` to
  hide empty workspaces.
* Hidden workspaces no longer reserve `widgetGap` spacing or wrapper padding.

# 7.4.0

## Compatibility

* `PrivacyInfo` gains a `PrivacyUnavailable` constructor. Custom exhaustive
  pattern matches should handle unavailable monitoring; `privacyInfoError`
  provides a total accessor for the error. Existing `activeNodes` accessors
  continue to work.

## Fixes

* Restore workspace labels before window icons in the default widget layout
  (#696). The bottom-left overlay remains available by setting
  `widgetBuilder = labelOverlayWidgetBuilder`.
* Initialize shared context state outside the registry lock, preventing
  deadlocks when an initializer accesses another state type. Concurrent
  callers share the result, and failed or cancelled initialization can be
  retried (#695).
* Keep the X11 request worker running after a synchronous request fails, while
  preserving cancellation. Property buffers now stay inside the worker's
  lifetime, and temporary error handlers are restored and released (#695).
* Show a warning when privacy monitoring fails instead of implying that no
  streams are active. Keep the last known activity visible and include the
  collection error in the tooltip (#695).
* Parse and safely quote desktop-entry command arguments, preserving quoted
  arguments, field-code expansion, and literal percent signs without
  interpreting arguments as shell expressions (#695).
* Prevent an expired notification from removing its replacement. Each
  notification generation has its own expiry, and formatted notification
  markup is preserved instead of being truncated mid-tag (#695).
* Apply the network graph's interface filter to its tooltip as well as its
  samples, so both report traffic for the same interfaces (#695).
* Share disk-usage polling by canonical path and polling interval, allowing
  multiple filesystems and cadences without reusing the first widget's
  settings (#695).
* Keep open tray menus synchronized with layout and property updates, fixing
  stale Wi-Fi lists and rejected clicks in nm-applet. Preserve hovered items
  and open submenus when services renumber menu item IDs.

## Packaging

* Require `xdg-desktop-entry >= 0.1.1.7` and `dbus-menu >= 0.1.4.0` so Hackage
  builds include the command-expansion and live-menu fixes.
* Propagate Nix build and check failures in CI instead of reporting a successful
  workflow after a failed build (#695).

# 7.3.1

## Fixes

* Fix `unsubscribe` removing every X11 event listener *except* the one it was
  asked to remove. Unsubscribed listeners kept firing while live ones were
  dropped, which is why the workspaces widget could stop updating after a
  display configuration change (#465). Thanks to @sgrb (#694).
* Stop `autoSizeImage` (the `ImageResize` scaling strategy and
  `imageMenuItemNew`) from growing without bound. Padding and border are now
  read at allocation time instead of once at construction, and an allocation
  that grows as a direct result of the pixbuf the widget just set is no longer
  answered with a larger pixbuf. Previously a stale border reading made every
  `size-allocate` request a slightly larger image, which pegged the CPU and
  leaked memory until the process was killed.
* Require `xdg-desktop-entry` with the fixed parser, so desktop files with
  localised keys such as `GenericName[de]` resolve again. Before this, the
  MPRIS2 player icon (and any other desktop-entry based icon lookup) fell back
  to the default icon for most real-world desktop files.

# 7.3.0

## Breaking changes

* `BarConfig` and `SimpleTaffyConfig` gained a `barCssClasses` field. Record
  updates against `defaultSimpleTaffyConfig` are unaffected, but positional
  construction and exhaustive pattern matches need updating.

## Features

* Add per-monitor simple bar configuration. `toTaffybarConfigPerMonitor` takes
  a `SimpleMonitorConfig` per monitor, whose key identifies the bar: reusing a
  key reuses the existing bar, and changing it rebuilds only that monitor's bar.
* Apply user-specified CSS classes to bar windows via the new `barCssClasses`
  field, so per-monitor bars can be styled independently.
* Add channel-based CPU package power telemetry in the new
  `System.Taffybar.Information.CPUPower` module, along with
  `cpuMonitorNewWithHoverAndPower` for a CPU monitor that reports package
  wattage in its label and tooltip.
* Refresh the disk usage widget on click via `diskUsageLabelNewWithRefresh` and
  `forceDiskUsageRefresh`, so a stale reading can be updated on demand rather
  than only on the poll interval.
* Add `manageWidgetResource` and `manageWidgetThreads` to
  `System.Taffybar.Widget.Util`, which scope a widget's acquired resources and
  worker threads to its realized lifetime, releasing them on unrealize or
  destroy.

## Fixes

* Fix a segfault in `pollingGraphNew`. The tooltip was set directly from the
  sampling thread, which races GTK's tooltip bookkeeping in
  `gtk_widget_queue_tooltip_query` and eventually corrupts the tooltip window
  list. The update now goes through `postGUIASync` like its sibling widgets.
  Thanks to Isaac Shapira for the diagnosis and fix.
* Stop the MPRIS2 player icon from driving a resize feedback loop. The icon
  used the `ImageResize` path, so a player whose icon lookup fell back
  repeatedly (e.g. Chromium) re-entered size-allocate on every fallback pixbuf
  swap, growing the bar and pegging the CPU. It now routes through the
  strategy-aware `scalingImage`, which renders via a `DrawingArea` and cannot
  retrigger allocation.
* Populate backlight state before starting the monitoring thread, so the widget
  shows a real value immediately instead of waiting for the first sample.

# 7.2.7

## Features

* Add shared channel-backed producers and channel-driven widget variants for
  CPU load, CPU frequency, memory, sysfs temperature, and NVIDIA telemetry.
* Add temporary coordinated wakeup subscriptions and let CPU graphs acquire a
  fast shared sampling cadence while hovered, releasing it when the pointer
  leaves.
* Add a configurable CPU-frequency information source and compact widget with
  average, range, and policy-count reporting.
* Enrich NVIDIA temperature tooltips with target and memory temperatures,
  thermal headroom, utilization, VRAM, power, fan, and performance-state
  readings. Sysfs temperature widgets can now include additional sensors in
  the tooltip without changing the compact label's aggregation.
* Add separate ASUS AC and battery power-profile controls and combine their
  state into one menu.
* Show the current day of Claude's 7-day usage window in the Anthropic usage
  widget when the OAuth endpoint reports a reset timestamp.
* Show the current day of Codex's 7-day usage window as a compact @N/7d@ value in
  the OpenAI usage widget when the endpoint reports an authoritative reset.
* Let OpenAI and Anthropic usage stacks render structured window-label parts
  with caller-supplied functions, so configurations can control ordering and
  separators without duplicating widget or usage-calculation internals.
* Allow text battery widgets to display UPower's current energy rate with the
  @$watts$@ placeholder or as battery input/output with @$signedWatts$@, and
  refresh the value on UPower sampling updates.
* Add polling-driven hover expansion and styling refinements to the prioritized
  StatusNotifier tray.

## Performance

* Slow hardware telemetry defaults, share producers across widgets, align
  periodic work through the coordinated wakeup scheduler, and suppress
  unchanged channel updates.
* Avoid invoking `nvidia-smi` while every detected NVIDIA device is
  runtime-suspended.
* Wait for wlsunset process-exit events instead of repeatedly polling process
  state while it is running.

## Fixes

* Show Codex's temporarily disabled 5-hour usage limit as unlimited while
  keeping its remaining 7-day window in the weekly row.
* Tolerate unreadable or concurrently replaced Anthropic transcript and
  credential files.

## Packaging

* Require `dbus-menu >= 0.1.3.4` for refresh reconciliation that preserves GTK
  menu items across asynchronous layout updates.

# 7.2.6

## Features

* Add NVIDIA GPU temperature information and a configurable polling widget
  backed by `nvidia-smi`.

## Fixes

* Require `status-notifier-item >= 0.3.2.16` and `gtk-sni-tray >= 0.2.1.4`,
  which collapse duplicate Ayatana tray items even when an application uses a
  freshly generated item identity for every instance.

# 7.2.5

## Features

* Add `System.Taffybar.WidgetPriority`, which supports priority-based dynamic
  hiding of bar widgets when the bar runs out of horizontal space. Wrapping a
  widget constructor with `withPriority` (re-exported from
  `System.Taffybar.SimpleConfig`) marks it as hideable; when the natural
  widths of the bar's widgets exceed the available width, prioritized widgets
  are hidden lowest-priority-first and shown again (with a hysteresis margin)
  when space frees up. Widgets without a priority are never hidden, and bars
  with no prioritized widgets behave exactly as before. Hidden widgets get the
  `priority-hidden` CSS class.

* The Anthropic usage widget now reports rate-limit utilization percentages
  and reset times from the OAuth usage endpoint that Claude Code itself polls,
  authenticated with the access token from Claude Code's local credentials
  file. Window labels display clean percentages (matching the OpenAI usage
  widget) whenever the endpoint is reachable, falling back to the existing
  transcript-derived token counts otherwise.

## Fixes

* Require `status-notifier-item >= 0.3.2.15` and `gtk-sni-tray >= 0.2.1.3`,
  which bound the DBus calls made during SNI tray host and watcher startup. A
  single unresponsive tray item (a process that owns its `StatusNotifierItem`
  bus name but never services its connection) could previously hang the tray
  widget build, and with it the entire bar, indefinitely.

# 7.2.4

## Packaging

* Release through the repository's GitHub Actions Hackage workflow, including
  generated Haddock documentation upload.

# 7.2.3

## Packaging

* Add a `wireplumber` flag, enabled by default, so package sets without
  WirePlumber 0.5 development libraries can disable the WirePlumber-backed
  audio modules and still build taffybar.

# 7.2.2

## Packaging

* Allow `QuickCheck-2.16` in the test library and test suite so Stackage
  Nightly can build taffybar with its current package set.

# 7.2.1

## Fixes

* Mark WirePlumber metadata-changed signal string parameters as nullable in the
  generated GI bindings, preventing crashes when WirePlumber emits NULL
  metadata values while clearing defaults.

## Packaging

* Bump the package version to 7.2.1.
* Require `gi-wireplumber >= 0.5.14.2` for the nullable
  metadata-changed signal binding.

# 7.2.0

## New Features

* Add the OmniMenu widget and supporting desktop-entry parsing updates.
* Add WirePlumber-backed audio information and expose it through the audio
  widget fallback path.
* Add Hyprland workspace history ordering, pinned-window tracking, special
  workspace remapping, and external workspace icon refresh support.
* Use the generated ChromeWindowInfo DBus client.

## Fixes

* Prefer live Hyprland backends over stale X11/Wayland environment state.
* Improve Hyprland lifecycle recovery, workspace redraws, workspace sorting,
  and workspace icon activation.
* Fix HiDPI scaled-image rendering and normalize menu icon sizing.
* Stabilize SNI tray ordering and prioritized tray hover expansion.
* Clean up Stan/compiler diagnostics across the monorepo.

## Packaging

* Bump companion-package lower bounds for the refreshed monorepo package
  releases.
* Add and depend on `gi-wireplumber >= 0.5.14.1`.
* Bump the package version to 7.2.0.

# 7.1.0

## New Features

* Add structured OpenAI usage information and an OpenAI usage widget.
* Add Anthropic usage information and an Anthropic usage widget.
* Expose the new OpenAI and Anthropic usage information/widget modules from
  the library.

## Fixes

* Refresh window state after Hyprland reconnects.
* Fix backend detection by preparing display environment variables before GTK
  initialization, preferring explicit X11 sessions over stale Wayland sockets,
  validating live Hyprland sockets, and detecting the backend from the GDK
  display when possible.
* Fix X11 strut/window handling by safely checking that realized GTK windows
  are X11 windows before lowering them.
* Handle non-X11 GDK windows safely.
* Stabilize CSS loading for themed end widgets.
* Apply end-widget pill palettes directly at runtime and use
  `nth-last-child` selectors for end pill rotation.

## Refactors

* Decouple layout and workspace/window information providers from widget
  rendering, and move shared workspace/window support helpers out of widget
  modules.
* Clean up imports and internal helper code in the Hyprland layout and
  workspaces modules.
* Refresh vendored companion-package code in the monorepo, including
  `dbus-hslogger`, `dbus-menu`, `gtk-sni-tray`, `gtk-strut`,
  `status-notifier-item`, `xdg-desktop-entry`, and `gtk-scaling-image`.

## Tests

* Add backend-detection coverage for explicit X11 sessions when ambient
  Wayland sockets are present.
* Add `network` to the unit-test dependencies for Unix socket test support.
* Clean up unit-test imports.

## Packaging

* Bump the package version to 7.1.0.
* Update `flake.lock`.

# 7.0.1

## Tray

* Avoid prioritized-collapsible tray rebuilds for overlay-icon, tooltip, and
  status-only updates that do not affect visible tray content.

## Packaging

* Require `gtk-sni-tray >= 0.2.1.1` and `status-notifier-item >= 0.3.2.13`
  so tray consumers pick up the host-side suppression of redundant no-op
  property update churn.

# 7.0.0

## Breaking Changes

* Remove the deprecated `System.Taffybar.Information.CPU` shim; use
  `System.Taffybar.Information.CPU2` instead.

## New Features

* Add `System.Taffybar.Widget.CoordinatedClock`, a shared wakeup-backed clock
  helper for coordinated time-based updates.
* Add label setup hooks for `MPRIS2` and `Windows` widgets so callers can
  customize label widgets after construction.
* Add `.graph-label` styling support for graph overlay labels and make overlay
  labels pass pointer events through to the underlying graph.

## Tray

* Move prioritized collapsible tray controls into the tray menu and auto-fit
  tray icons within the available space.
* Reduce prioritized/collapsible tray churn by deferring visibility until
  state is ready, preserving item identities, refreshing in place, and dropping
  stale rebuilds before swapping.
* Fix tray flicker and async menu regressions, prevent duplicate tray contexts
  during async initialization, eliminate duplicate startup icons, and avoid
  routine update churn.
* Improve `status-notifier-item` reconciliation so logical tray items are
  deduplicated across bus-name churn, including KDE/Qt multi-connection
  registrations.

## Fixes

* Switch `System.Taffybar.Information.CPU2.getCPULoadChan` to coordinated
  wakeups and run CPU widgets on the shared wakeup scheduler.
* Fix `MPRIS2` updates so widget visibility and CSS class changes happen in the
  same GTK sync.
* Watch XMonad visible-workspace updates so EWMH workspace state stays current
  after visibility changes.

## Packaging

* Build against monorepo-local companion packages and extract shared pixbuf
  scaling and auto-fill image helpers into the new `gtk-scaling-image`
  package.

# 6.0.0

## Breaking Changes

* Remove legacy workspace widget implementations.

## Fixes

* Fix workspace filter visibility after bar recreation.
* Fix window icon cache poisoning on failed lookups.

## Tests

* Refresh appearance golden images.

# 5.2.1

## Fixes

* Guard EWMH window-icon property subscriptions behind X11 context presence to
  avoid non-X11 build/runtime failures.

## Tests

* Simplify appearance snapshot apps/tests to a single workspaces mode by
  removing legacy channel-workspaces snapshot wiring and flags.

# 5.2.0

## New Features

* Add optional `barLevels` support to `BarConfig`/`SimpleTaffyConfig` for
  stacked multi-row bars with per-level `start`/`center`/`end` widget lists.
* Keep backward compatibility for existing configs: when `barLevels` is
  `Nothing`, the legacy single-row widget fields are used unchanged.
* Add `mpris2NewWithControls`, an opt-in MPRIS2 constructor that shows
  previous/play-pause/next controls gated by player capabilities
  (`CanGoPrevious`, `CanPlay`, `CanPause`, `CanGoNext`).
* Add channel-based CPU sampling via
  `System.Taffybar.Information.CPU2.getCPULoadChan`, and switch CPU widgets to
  use the channel-backed implementation.

## Deprecations

* Deprecate `System.Taffybar.Information.CPU` and
  `System.Taffybar.Information.CPU.cpuLoad`.
* Deprecate non-channel CPU2 polling/parsing entry points:
  `System.Taffybar.Information.CPU2.getCPUInfo` and
  `System.Taffybar.Information.CPU2.getCPULoad`.

## Dependency Bumps

 * Bump `gtk-sni-tray` lower bound to 0.1.14.0.
 * Bump `status-notifier-item` lower bound to 0.3.2.6, pulling in important
   robustness fixes for the StatusNotifier host/watcher implementations
   (registration ownership checks, restart deduplication, cache-backed restore,
   and better reconciliation after watcher restarts).

## Tray

 * Add optional SNI tray priority pass-through via new additive constructors
   while keeping existing tray constructors backwards compatible.
 * Add a collapsible SNI tray widget with overflow indicator and expand/collapse
   interaction.
 * Add a prioritized collapsible SNI tray variant with:
   persisted icon priorities, a button-driven priority edit mode, explicit
   expand/collapse toggle, and priority threshold filtering.
 * Put prioritized-collapsible tray implementation in its own module:
   `System.Taffybar.Widget.SNITray.PrioritizedCollapsible`.
 * Make equal-priority icon ordering stable in the prioritized collapsible tray
   using deterministic per-item identity tie-breaking.
 * Improve prioritized collapsible tray UX:
   separate icon buttons for expand/edit/settings, menu-based priority editing,
   and menu controls for max-visible and threshold settings.
 * StatusNotifier host/watcher behavior is now significantly more robust via the
   `status-notifier-item` update (better restart handling, deduplication, and
   state reconciliation).

## Tests

 * Add a new X11 appearance golden test for two-level bars
   (`appearance-ewmh-bar-levels.png`).
 * Extend Hyprland VM appearance checks to exercise `--levels` rendering and
   assert multi-row output markers.

# 5.1.3

## Dependency Bumps

 * Bump `dbus-menu` lower bound to 0.1.3.2 for GHC 9.12 compatibility.
 * Bump `gtk-sni-tray` lower bound to 0.1.14.2 for GHC 9.12 compatibility.

# 5.1.2

## Dependency Bumps

 * Bump `dbus-menu` lower bound to 0.1.3.1.
 * Bump `gtk-sni-tray` lower bound to 0.1.13.2.

# 5.1.1

## Dependency Bumps

 * Bump `dbus-menu` lower bound to 0.1.3.0 for menu-level click dispatch.
 * Bump `gtk-sni-tray` lower bound to 0.1.13.1.

# 5.1.0

## New Widgets

 * **ScreenLock** — Screen lock indicator and toggle via DBus.
 * **Wlsunset** — Wlsunset (blue light filter) status and toggle.

## Dependency Bumps

 * Bump `dbus-menu` lower bound to 0.1.1.0.
 * Bump `gtk-sni-tray` lower bound to 0.1.13.0.

# 5.0.0

## Wayland Support

 * Add Wayland backend using `gtk-layer-shell`, enabling taffybar to run
   natively on Wayland compositors.
 * Add Hyprland integration with event-driven workspaces, windows, and layout
   widgets via IPC sockets.
 * Auto-detect backend (X11 vs Wayland) based on environment — requires a
   Wayland socket for the Wayland backend.
 * Dynamically update layer-shell exclusive zone on bar resize.
 * Rebuild Hyprland workspace widgets after bar window recreation (e.g. after
   `hyprctl reload`).
 * Refresh Hyprland widgets on event-socket reconnect.
 * Store Hyprland client on Context for shared access across widgets.
 * Sort Hyprland workspace icons by window position.

## New Widgets

 * **Bluetooth** — Bluetooth adapter status via DBus.
 * **DiskUsage** — Disk usage monitoring backed by `disk-free-space`.
 * **WirePlumber** — PipeWire audio volume/mute via WirePlumber DBus.
 * **Temperature** — System temperature monitoring with icon and label variants.
 * **Privacy** — Microphone/screen-share indicator via PipeWire.
 * **Inhibitor** — Idle/sleep inhibitor toggle via `systemd-inhibit`.
 * **PowerProfiles** — Power profiles daemon widget (power-saver/balanced/performance).
 * **KeyboardState** — Caps Lock, Num Lock, Scroll Lock indicator.
 * **Systemd** — Failed systemd units monitoring.
 * **BatteryDonut** — Cairo-rendered donut battery gauge with optional label.
 * **BatteryTextIcon** — Nerd Font glyph battery indicator.
 * **SNIMenu** — Click-to-open DBus menu for StatusNotifierItem tray icons.

## New Widget Variants

 * Most new widgets ship with icon-only, label-only, and combined icon+label
   variants using a shared `buildIconLabelBox` utility.
 * **Backlight** — add icon-only and combined icon+label variants.
 * **DiskUsage** — add icon-only and combined icon+label variants.
 * **NetworkManager** — separate icon and text into independent composable widgets.
 * **PulseAudio** — separate icon and text into independent composable widgets.

## Improvements

 * **PulseAudio**: completely rewritten — event-driven via DBus `ListenForSignal`
   peer-to-peer updates, replacing the old polling approach. Per-sink info is
   cached for efficiency.
 * **NetworkManager**: add unified network info and composable widget set.
 * **Backlight**: event-driven updates via libudev instead of polling.
 * Refactor icon widgets to use `ScalingImage` instead of `autoSizeImage`.
 * Workspaces: share overlay/icon/label widget helpers across X11 and Hyprland.
 * HyprlandWorkspaces: composable WWC controller pattern, incremental cache,
   and default workspace filters.
 * Raise CSS provider priority for more predictable theming.
 * Runtime-configurable log levels via YAML file.
 * Relax `scotty` upper bound to `< 0.31`.
 * Tested with GHC 9.8, 9.10, and 9.12.

## Bug Fixes

 * Fix `autoFillImage` to only expand `DrawingArea` in the cross-axis direction.
 * Fix MPRIS2 `OverloadedStrings` and add show/hide for outer widget.
 * Guard `initForWindow` to prevent GTK assertion failure on already-mapped windows.
 * Use `menuPopupAtPointer` for correct SNIMenu positioning.

## Breaking Changes

 * The PulseAudio widget API has been replaced — old `Audio` widget/info modules
   are superseded by the new event-driven `PulseAudio` module.
 * NetworkManager widget API refactored into separate icon and text sub-widgets.
 * Icon widgets now use `ScalingImage` instead of `autoSizeImage`.
 * New dependency on `gi-gtk-layer-shell` (for Wayland support).
 * New dependency on `dbus-menu` (for SNIMenu widget).
 * Bump `dbus-hslogger` lower bound to `0.1.1.0`.
 * Bump `gtk-sni-tray` to `0.1.11.2`.

## Documentation

 * Document that the PulseAudio widget requires PulseAudio's DBus protocol
   to be enabled (load @module-dbus-protocol@), otherwise it may display
   @vol: n/a@.

# 4.1.1

## Improvements

 * Add [`pollingLabelWithVariableDelayAndRefresh`][pollingLabelWithVariableDelayAndRefresh]. The [`WttrIn`][WttrIn] widget uses this.

[pollingLabelWithVariableDelayAndRefresh]: https://hackage.haskell.org/package/taffybar-4.1.1/docs/System-Taffybar-Widget-Generic-PollingLabel.html#v:pollingLabelWithVariableDelayAndRefresh

[WttrIn]: https://hackage.haskell.org/package/taffybar-4.1.1/docs/System-Taffybar-Widget-WttrIn.html

## Breaking Changes

 * Use version-named package build dependencies. Users building their
   configurations with Stack or Nix may need to do likewise. That is,
   change:
    - `gi-gtk` → `gi-gtk3`
    - `gi-gdk` → `gi-gdk3`
    - `gi-gdkx11` → `gi-gdkx113`

 * Taffybar is tested with GHC versions 9.8 and 9.10.
   Other versions may or may not work.


# 4.1.0

## Breaking Changes

 * The [`BroadcastChan`][broadcast-chan] dependency has not received
   Cabal revisions for a while, so is replaced with [`Control.Concurrent.STM.TChan`][tchan].
   Some types in `System.Taffybar.Hooks` and `System.Taffybar.Information.{Battery,Chrome,Crypto}` change accordingly.

[broadcast-chan]: https://hackage.haskell.org/package/broadcast-chan
[tchan]: https://hackage.haskell.org/package/stm-2.5.1.0/docs/Control-Concurrent-STM-TChan.html

## Improvements

 * Add icon next to window label in Windows widget. This can be configured
   with [`WindowsConfig(getActiveWindowIconPixbuf)`][WindowsConfig].

 * Taffybar now watches its CSS files with inotify. Changes to CSS
   should be visible immediately after saving the file.

   If Taffybar is not running in a terminal, and the process receives
   a `SIGHUP` signal, then it will restart the inotify instance and
   reload the CSS files.

[WindowsConfig]: https://hackage.haskell.org/package/taffybar-4.1.0/docs/System-Taffybar-Widget-Windows.html#t:WindowsConfig


# 4.0.3

## Breaking Changes

 * Taffybar is tested with GHC versions >= 9.2 && < 9.10.
   Other versions may or may not work.

 * The following symbols have been deprecated (not removed):
    - `System.Taffybar.SimpleConfig.toTaffyConfig` -
      Use [`toTaffybarConfig`][toTaffybarConfig] instead.
    - `System.Taffybar.Support.PagerHints` -
      Use the [`XMonad.Hooks.TaffybarPagerHints`][TaffybarPagerHints] module instead.
    - `System.Taffybar.Util`:
        * `liftReader` - Use [`Control.Monad.Trans.Reader.mapReaderT`][mapReaderT] instead.
        * `logPrintFDebug` -  Use [`logPrintF`][logPrintF] instead.
        * `(??)` - Use `f <*> pure a` instead.
        * `runCommandFromPath` - Use [`runCommand`][runCommand] instead.

[toTaffybarConfig]: https://hackage.haskell.org/package/taffybar-4.0.3/docs/System-Taffybar-SimpleConfig.html#v:toTaffybarConfig
[TaffybarPagerHints]: https://hackage.haskell.org/package/xmonad-contrib-0.18.1/docs/XMonad-Hooks-TaffybarPagerHints.html
[mapReaderT]: https://hackage.haskell.org/package/transformers-0.6.1.0/docs/Control-Monad-Trans-Reader.html#v:mapReaderT
[logPrintF]: https://hackage.haskell.org/package/taffybar-4.0.3/docs/System-Taffybar-Util.html#v:logPrintF
[runCommand]: https://hackage.haskell.org/package/taffybar-4.0.3/docs/System-Taffybar-Util.html#v:runCommand

## Improvements

 * Revise and expand documentation.

 * Some code cleanups such as applying HLint suggestions, fixing
   compiler warnings, cleaning module imports.

 * The Nix code for `flake.nix` was streamlined, because upstream
   nixpkgs already contains the necessary derivation overrides.

## Bug Fixes

 * Fix handling of Ctrl-C.

 * Improve logging in [`System.Taffybar.Information.Battery`](https://hackage.haskell.org/package/taffybar-4.0.3/docs/System-Taffybar-Information-Battery.html)
   and [`System.Taffybar.WindowIcon`](https://hackage.haskell.org/package/taffybar-4.0.3/docs/System-Taffybar-WindowIcon.html).


# 4.0.2

 * Taffybar can now build with GHC 9.6.

 * Allow building with Scotty 0.22.

 * Drop unused `ConfigFile` dependency.


# 4.0.1

## Improvements

 * Taffybar can now build with GHC 9.4.

 * Adds a `flake.nix`.

## Bug Fixes

 * `Gtk.widgetShowAll` is run on the widget created by `cryptoPriceLabelWithIcon`,
   so that it shows up by default.

 * Fix misleading precision of rgba() parameters in `taffybar.css`.

 * Remove `cryptocurrency` Cabal flag, which is now unnecessary.


# 4.0.0

## Breaking Changes

 * `simpleTaffybar` now starts taffybar using `startTaffybar` instead of
   `dyreTaffybar`. Use `simpleDyreTaffybar` to start taffybar with
   `dyreTaffybar` as before.

 * The `cssPath` fields in 'SimpleTaffyConfig' and 'TaffybarConfig' have been
   renamed to `cssPaths` and have type `[FilePath]` instead of `Maybe Filepath`.

 * The module `System.Taffybar.Widget.Decorators` has been removed. The
   functions that were in that module can now be found in
   `System.Taffybar.Widget.Util`.

 * The `barHeight` property of `SimpleTaffyConfig` is now a `StrutSize`. This
   means that in addition to specifying an exact pixel count for the height of
   taffybar, it is also possible to specify a fraction of the screen that it
   should occupy. See the docs for `StrutSize` for more details.

## New Features

 * A new module `System.Taffybar.Widget.Crypto` that contains widgets that display
   the prices of crypto assets with icons was added.

 * `textBatteryNewLabelAction` provides a version of the text battery widget to
   which a custom label updater function can be provided.

 * The textual battery widget now applies classes according to its charge level
   that can be used to style the battery text with css.

 * A generalized interface to the text battery widget that accepts an arbitrary
   update function is available at `textBatteryNewLabelAction`.

 * New workspace widget builder `buildLabelOverlayController` that overlays the
   workspace label on top of the the workspace icons.

 * It is now possible to customize the player widgets of the MPRIS2 Widget by
   using the new function `mpris2NewWithConfig`.

 * Classes are added to the MPRIS2 Widget to indicate whether or not it has
   visible player children.

 * The default MPRIS2 player widget now sends the play pause message to the
   relevant player when clicked.

 * New `pollingGraphNewWithTooltip` that allows to specify a tooltip.

 * New `networkGraphNewWith` that allows to configure a tooltip format, scaling
   and network interfaces via function.

 * New `showMemoryInfo` exposed from `MemoryMonitor` that can be used to format
   tooltips.

 * Swap variables are added to `MemoryMonitor`.

 * Many types have `Default` instances.

 * Window titles are shown on hover.

 * Allow sorting workspace window icons by _NET_CLIENT_LIST_STACKING.

## Changes

 * Graph labels are now overlayed on top of the graph instead of placed beside
   them.

 * MPRIS2 Widgets will remain visible when their players are in the paused state.

 * `getSongInfo` now doesn't automatically return `Nothing` when `xesam:artist`
   is missing. This makes the MPRIS2 Widget display in more situations than
   before.

 * Network graph will have a tooltip by default.

 * The SNI Tray will respect `ItemIsMenu` property to handle mouse left click.

## Bug Fixes

 * Center widgets will now properly expand vertically.

 * Errors, including icon missing from theme errors, in workspace pixbuf getters
   are now handled gracefully.

 * A workaround to properly display the chrome icon in MPRIS was added.

# 3.3.0

## Bug Fixes

 * Compatibility with newer versions of GHC.

## New Features

 * A wttr.in widget was added.

 * Make memoryAvailable action available inside the Text MemoryMonitor widget.

 * The SNI Tray supports triggering Activate and SecondaryActivate on icons.

 * Better formatting for Text MemoryMonitor Widget

# 3.2.2

## Bug Fixes

 * Solve space leaks on `updateSamples` and `getDeviceUpDown` (#472).

 * Prevent crash when using mpris2New and librsvg is not available (#478).

 * Fixed compilation issues that appear when using ghc 8.8.

# 3.2.1

## Bug Fixes

 * The workspaces widget now listens on the additional EWMH properties that it
   needs to in order to properly update things when the active window changes.
   This problem likely only emerged recently because xmonad has recently become
   much more conservative about emitting change events (#454).

 * The workspaces widget listens for changes to window geometry (similar to
   above) (#456).

# 3.2.0

## New Features

 * The Layout widget can now be styled with the css class "layout-label".

 * A new polling label function `pollingLabelWithVariableDelay` that allows for
   variable poll times was added.

 * A new widget `System.Taffybar.Widget.SimpleCommandButton` was added.

 * Taffybar now outputs colorized and annotated logs by default.

## Breaking Changes

 * The file specified in the cssPath parameter in config is now used instead of,
   rather than in addition to the default user config file.

 * All parameters are now passed to `textClockNewWith` as part of the
   ClockConfig it receives. A new mechanism for rounded variable polling should
   allow the clock to always remain accurate (to the precision selected by the
   user) without having a very high polling rate, thus reducing CPU usage.

 * The polling label functions no longer accept a default text parameter.

## Miscellaneous

 * Battery updates are only triggered when a more limited number of UPower
   properties are changed. This can be customized by manually calling
   `setupDisplayBatteryChanVar` as a hook.

## Bug Fixes

 * Calendar pops up below bar without hiding any other widget #261.

 * Avoid failing when parsing XDG Desktop files with unrecognized application
   type, which previously resulted in "Prelude.read: no parse" #447.

 * Use XDG data dir so that taffybar dbus toggling functions correctly when
   taffybar is installed in a location that is not writable by the user. This is
   the case with nix when it is installed in the nix store #452.

# 3.1.2

## Updates

 * Weather now uses new uris and https (Kirill Zaborsky)

 * Bump the version of gi-gdkpixbuf, this fixes nixpkgs compilation

# 3.1.0

## New Features

 * A new module Chrome which makes it so that Workspaces can display the
   favicons of the website that the chrome window is currently visiting.

# 3.0.0

## Breaking Changes

 * Taffybar has replaced gtk2hs with gi-gtk everywhere. All widgets must now be
   created with gi-gtk.

# 2.0.0

## Breaking Changes

 * An entirely new config system has been put in place. TaffybarConfig now lives
   in System.Taffybar.Context, but for most users, System.Taffybar.SimpleConfig
   is the configuration interface that should be used.

 * The main entry point to taffybar is now dyreTaffybar instead of
   defaultTaffybar.

 * All widget constructors provided to both config systems must now be of type
   `TaffyIO Gtk.Widget`. If you have an existing `IO Gtk.Widget` you can convert it
   using liftIO. All widgets provided by taffybar are now of type
   `MonadIO m => m Gtk.Widget`, or specialized to `TaffyIO Gtk.Widgets`.

 * The `graphBackgroundColor` and `graphBorderColor` fields are now RGBA
   quadruples instead of RGB triples.

 * Module removals:

   - WorkspaceSwitcher: Workspaces is much more abstract and makes this widget
     redundant.
   - Pager: The Context module solves the problem that Pager solved in a much
     more general way. It also makes it so that the user doesn't even need to
     know about the Pager component at all.
   - TaffyPager: Since you no longer need to explicitly initialize a Pager, it's
     not really very hard to simply add the (Workspaces, Layout, Windows) triple
     to your config any more.
   - XMonadLog: This module has long been deprecated

 * Module moves:

   - Everything in System.Information has been moved to
     System.Information.Taffybar
   - All Widgets that were found in System.Taffybar have been moved to
     System.Taffybar.Widget
   - The helper widgets that were previously located in System.Taffybar.Widgets
     have been moved to System.Taffybar.Widget.Generic

 * Module renames:

	- WorkspaceHUD -> Workspaces
	- WindowSwitcher -> Windows
	- LayoutSwitcher -> Layout
	- ToggleMonitors -> DBus.Toggle

  * Module deprecations:

    - System.Taffybar.Widget.Systray (Use SNITray instead)
	- System.Taffybar.Widget.NetMonitor (Use
      System.Taffybar.Widget.Text.NetworkMonitor instead)

 * Many widgets have subtle interface changes that may break existing configurations.

## New Features

 * Widgets can now be placed in the center of taffybar with the `centerWidgets`
   configuration parameter.

 * taffybar is now transparent by default, but you will need to use a compositor
   for transparency to work. https://github.com/chjj/compton is recommended. If
   you do not want a transparent taffybar set a background color on the class
   `TaffyBox` in taffybar.css.

 * StatusNotifierItem support has been added to taffybar in the SNITray module.

 * Monitor configuration changes are handled automatically. Unfortunately the
   bar must be completely recreated when this happens.

 * New network monitor widgets `System.Taffybar.Widget.Text.NetworkMonitor`
   and `System.Taffybar.Widget.NetworkGraph` were added.

 * All widgets are now exported in `System.Taffybar.Widget`, which should
   eliminate the need to import widgets explicitly.

# 1.0.2

## Bug Fixes

 * Fix long standing memory leak that was caused by a failure to free memory
   allocated for gtk pixbufs.
 * Widgets unregister from X11 event listening.

# 1.0.0

## Breaking Changes

 * Migrate from Gtk2 to Gtk3, which replaces rc theming with css theming (Ivan Malison)

## New Features

 * Support for taffybar on multiple monitors (Ivan Malison)
 * D-Bus toggling of taffybar per monitor (Ivan Malison)
 * A new workspace switcher widget called WorkspaceHUD (Ivan Malison)
 * Support for multiple batteries via ``batteryContextsNew`` (Edd Steel)
 * Add support for IO actions to configure vertical bar widgets
 * Images in WorkspaceSwitcher - images are taken from EWMH via \_NET\_WM_ICON (Elliot Wolk)
 * Preliminary support for i3wm (Saksham Sharma)
 * Support for multiple network interfaces in NetMonitor (Robert Klotzner)
 * Add a pager config field that configures the construction of window switcher titles (Ivan Malison)
 * Quick start script for installing from git with stack (Ivan Malison)
 * Add a volume widget (Nick Hu and Abdul Sattar)
 * Add available memory field to MemoryInfo (Will Price)
 * The freedesktop.org notifications widget now allows for notifications to
   never expire and can handle multiple notifications at once. In particular the
   default formatter now shows the number of pending notifications (Daniel
   Oliveira)
 * Battery bar is more informative (Samshak Sharma)
 * Network monitor speeds are auto formatted to use the most appropriate units (TeXitoi)
 * A new freedesktop.org menu widget (u11gh)

...and many smaller tweaks.

## Bug Fixes

 * Fixes for outdated weather information sources
 * Various styling fixes in the gtkrc code
 * Share a single X11Connection between all components to fix the `user error
   (openDisplay)` error (Ivan Malison)
 * Call initThreads at startup. This fixes ```taffybar-linux-x86_64:
   xcb_io.c:259: poll_for_event: Assertion `!xcb_xlib_threads_sequence_lost'
   failed.``` (Ivan Malison)
 * Add an eventBox to window switcher to allow setting its background (Ivan Malison)
 * #105 Prevent taffybar from crashing when two windows are closed
   simultaneously, or when taffybar otherwise requests data about a window that
   no longer exists.

# 0.4.6

 * Fix a longstanding bug in loading .rc files (Peder Stray)
 * Add support for scrolling in the workspace switcher (Saksham Sharma)
 * Improve default formatting of empty workspaces in the pager (Saksham Sharma)
 * Relax gtk version bounds

# 0.4.5

 * GHC 7.10 compat

# 0.4.4

 * Fix compilation with gtk 0.13.1

# 0.4.3

 * Try again to fix the network dependency

# 0.4.2

 * Expand the version range for time
 * Depend on network-uri instead of network

# 0.4.1

 * Make the clock react to time zone changes

# 0.4.0

## Features

 * Resize the bar when the screen configuration changes (Robert Helgesson)
 * Support bypassing `dyre` by exposing `taffybarMain` (Christian Hoener zu Siederdissen)
 * Textual CPU and memory monitors (Zakhar Voit)
 * A new window switcher menu in the pager (José Alfredo Romero L)
 * Dynamic workspace support in the workspace switcher (Nick Hu)
 * More configurable network monitor (Arseniy Seroka)
 * New widget: text-based command runner (Arseniy Seroka)
 * The Graph widget supports lines graphs (via graphDataStyles) (Joachim Breitner)
 * Compile with gtk2hs 0.13

## Bug Fixes

 * Reduce wakeups by tweaking the default GHC RTS options (Joachim Breitner)
 * UTF8 fixes (Nathan Maxson)
 * Various fixes to EWMH support (José Alfredo Romero L)

## Deprecations

The `XMonadLog` module is deprecated.  This module let taffybar display XMonad desktop information through a dbus connection.  The EWMH desktop support by José Alfredo Romero L is better in every way, so that (through TaffyPager) is the recommended replacement.  Upgrading should be straightforward.


# 0.3.0:

 * A new pager (System.Taffybar.TaffyPager) from José A. Romero L.  This pager is a drop-in replacement for the dbus-based XMonadLog widget.  It communicates via X atoms and EWMH like a real pager.  It even supports changing workspaces by clicking on them.  I recommend this over the old widget.
 * Added an MPRIS2 widget (contributed by Igor Babuschkin)
 * Ported to use the newer merged dbus library instead of dbus-client/dbus-core (contributed by CJ van den Berg)
 * Finally have the calendar widget pop up over the date/time widget (contributed by José A. Romero)
 * GHC 7.6 compatibility
 * Vertical bars can now have dynamic background colors (suggested by Elliot Wolk)
 * Bug fixes

# 0.2.1:

 * More robust strut handling for multiple monitors of different sizes (contributed by Morgan Gibson)
 * New widgets from José A. Romero (network monitor, fs monitor, another CPU monitor)
 * Allow the bar widget to grow vertically (also contributed by José A. Romero)

# 0.2.0:

 * Add some more flexible formatting options for the XMonadLog widget (contributed by cnervi).
 * Make the PollingLabel more robust with an exception handler for IOExceptions
 * Added more documentation for a few widgets

# 0.1.3:

 * Depend on gtk 0.12.1+ to be able to build under ghc 7.2
 * Fix the background colors in the calendar so that it follows the GTK theme instead of the bar-specific color settings
 * Fix the display of non-ASCII window titles in the XMonad log applet (assuming you use the dbusLog function)
 * Add a horrible hack to force the bar to not resize to be larger than the screen due to notifications or long window titles

# 0.1.2:

 * Readable widget for freedesktop notifications
 * Fixed a few potential deadlocks on startup
 * Use the GTK+ rc-file styling system for colors instead
