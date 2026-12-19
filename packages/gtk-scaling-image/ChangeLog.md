# Changelog for gtk-scaling-image

## 0.1.0.2 - 2026-12-18

- Fix `autoFillImage` collapsing to a 1px size request when `style-updated`
  fires before first layout or when `widgetSetSizeRequest` is invoked
  synchronously during `size-allocate` (fixes workspace/tray icons disappearing
  until a sibling relayout on rapid workspace switches).
- Defer size-request updates triggered during `size-allocate` via a
  deduplicated GLib idle callback and re-evaluate on `map` if uninitialized.
- Drop stale cached pixbufs when a forced refresh returns `Nothing` and eagerly
  release replaced or destroyed scaled `GdkPixbuf` objects.

## 0.1.0.1 - 2026-05-13

- Fix scaled image rendering on HiDPI displays.
- Normalize auto-fill icon resolution for menu and tray consumers.
- Clean up compiler warnings.

## 0.1.0.0

- Initial release.
- Extract generic pixbuf scaling, CSS inset measurement, and draw-based
  auto-fill image helpers from `taffybar` and `gtk-sni-tray`.
