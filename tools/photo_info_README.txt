PHOTO INFO - desktop right-click menu item
==========================================

What it does
  Right-click the desktop background > "Photo info (date and location)".
  A dialog shows the current wallpaper's file name, date taken, latitude /
  longitude, and the nearest place (town, state, country).

Files (C:\Users\Steve\tools\)
  photo_info.pyw        The script (run with pythonw, no console window).
  photo_info_menu.reg   Registers the menu item. Right-click > Merge, accept UAC.
  photo_info_README.txt This file.

How it works
  - The slideshow copies each image to Themes\TranscodedWallpaper, but the
    original path is stored in HKCU\Control Panel\Desktop\TranscodedImageCache
    (UTF-16 string starting at byte 24). The script reads that.
  - Date comes from EXIF DateTimeOriginal (falls back to the file's modified
    date and says so). GPS comes from the EXIF GPS block via Pillow.
  - Place name comes from OpenStreetMap Nominatim (zoom 12). The photo's
    coordinates are sent to that service on each lookup. Offline, the dialog
    still shows date and coordinates. Remote spots give a county, not a town.

Install / remove
  Install: merge photo_info_menu.reg (writes HKLM, so UAC is required).
  Remove:  delete HKLM\SOFTWARE\Classes\Directory\Background\shell\PhotoInfo.
  The paths in the .reg are hard-coded to this PC (Python310, C:\Users\Steve).

Gotchas learned
  - A per-user (HKCU) entry under DesktopBackground\Shell or
    Directory\Background\shell was valid and visible in HKCR but did NOT show
    in the menu, even after restarting Explorer. The same key under HKLM
    (where Git GUI Here lives) works. Cause unknown.
  - A script that relaunches itself with Start-Process -Verb RunAs looped
    endlessly here with no UAC prompt. Use a .reg file instead.
  - The entry is under Directory\Background, so it also appears when you
    right-click empty space inside an Explorer folder.
  - Reads the first monitor's wallpaper only (TranscodedImageCache, not _000.._004).
  - Pillow returns GPS values as rationals; convert with float() before formatting.