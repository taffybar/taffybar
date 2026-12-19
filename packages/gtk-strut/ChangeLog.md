# Changelog for gtk-strut

## 0.1.4.2 - 2026-12-18

- Free the temporary C array allocated by `strutSettingsToPtr` in `setStrut`
  after updating `_NET_WM_STRUT_PARTIAL`.

## 0.1.4.1 - 2026-05-13

- Fix X11 strut sizing and safely handle non-X11 GTK windows.
- Clean up compiler warnings.

## 0.1.4.0

- Use the `gi-gtk3` and `gi-gdk3` build dependencies, which have been
  renamed from `gi-gtk` and `gi-gdk`.
