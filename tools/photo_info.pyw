"""Show date taken + GPS location of the current desktop wallpaper photo.

Source photo comes from the TranscodedImageCache registry value (the slideshow
copies the image to TranscodedWallpaper, so the original path is stored there).
Place name comes from OpenStreetMap Nominatim (the coordinates are sent to it).
Launched from the desktop right-click menu; see tools\\install_photo_info_menu.ps1.
"""
import json
import os
import urllib.parse
import urllib.request
import winreg
from datetime import datetime
from tkinter import Tk, messagebox

from PIL import Image


def current_wallpaper():
    with winreg.OpenKey(winreg.HKEY_CURRENT_USER, r"Control Panel\Desktop") as k:
        blob, _ = winreg.QueryValueEx(k, "TranscodedImageCache")
    return blob[24:].decode("utf-16-le").split("\0")[0]


def dms(v, ref):
    d = float(v[0]) + float(v[1]) / 60 + float(v[2]) / 3600
    return -d if ref in ("S", "W") else d


def place(lat, lon):
    q = urllib.parse.urlencode({"lat": lat, "lon": lon, "format": "jsonv2",
                                "zoom": 12, "accept-language": "en"})
    req = urllib.request.Request("https://nominatim.openstreetmap.org/reverse?" + q,
                                 headers={"User-Agent": "desktop-photo-info/1.0"})
    with urllib.request.urlopen(req, timeout=10) as r:
        a = json.load(r).get("address", {})
    town = next((a[k] for k in ("city", "town", "village", "hamlet", "suburb", "county") if k in a), None)
    return ", ".join(x for x in (town, a.get("state"), a.get("country")) if x)


def main():
    root = Tk()
    root.withdraw()
    root.attributes("-topmost", True)
    path = current_wallpaper()
    lines = [os.path.basename(path)]
    try:
        exif = Image.open(path).getexif()
    except OSError as e:
        messagebox.showerror("Photo info", f"{path}\n\nCannot read: {e}")
        return
    taken = exif.get_ifd(0x8769).get(36867) or exif.get(306)
    if taken:
        dt = datetime.strptime(taken, "%Y:%m:%d %H:%M:%S")
        lines.append("Taken: " + dt.strftime("%A, %B %d, %Y  %I:%M %p").replace(" 0", " "))
    else:
        mt = datetime.fromtimestamp(os.path.getmtime(path))
        lines.append("Taken: no EXIF date (file modified " + mt.strftime("%B %d, %Y") + ")")

    gps = exif.get_ifd(0x8825)
    if 2 in gps and 4 in gps:
        lat, lon = dms(gps[2], gps[1]), dms(gps[4], gps[3])
        lines.append(f"Lat/Lon: {lat:.5f}, {lon:.5f}")
        try:
            lines.append("Near: " + (place(lat, lon) or "no place found"))
        except OSError as e:
            lines.append(f"Near: lookup failed ({e})")
    else:
        lines.append("Location: no GPS data in this photo")
    messagebox.showinfo("Photo info", "\n".join(lines))


main()
