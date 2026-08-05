# Displaying a FITS image with a grid and additional information

# This tool was created primarily using ChatGPT (with modifications)


import sys
import sys
from pathlib import Path

import numpy as np
import matplotlib.pyplot as plt

from astropy.io import fits
from astropy.wcs import WCS
from astropy.wcs.utils import proj_plane_pixel_scales
from astropy.coordinates import SkyCoord
import astropy.units as u


# -------------------------------------------------------
# Parameters
# -------------------------------------------------------

if len(sys.argv) < 2:
    print("Usage:")
    print("   python fits_grid.py image.fits [output.png]")
    sys.exit(1)

fits_file = sys.argv[1]

if len(sys.argv) >= 3:
    png_file = sys.argv[2]
else:
    #png_file = str(Path(fits_file).with_suffix(".png"))
    png_file = None


# -------------------------------------------------------
# Load FITS
# -------------------------------------------------------

hdu = fits.open(fits_file)[0]

data = hdu.data

while data.ndim > 2:
    data = data[0]

wcs = WCS(hdu.header)

ny, nx = data.shape


# -------------------------------------------------------
# Image stretch
# -------------------------------------------------------

vmin = np.percentile(data, 1)
vmax = np.percentile(data, 99.5)


# -------------------------------------------------------
# Figure
# -------------------------------------------------------

fig = plt.figure(figsize=(10, 8))
ax = plt.subplot(projection=wcs)

ax.imshow(data, origin="lower", cmap="gray", vmin=vmin, vmax=vmax)


# -------------------------------------------------------
# Field size
# -------------------------------------------------------

c00 = wcs.pixel_to_world(0, 0)
c10 = wcs.pixel_to_world(nx, 0)
c01 = wcs.pixel_to_world(0, ny)

width_arcmin = c00.separation(c10).arcmin
height_arcmin = c00.separation(c01).arcmin

field_size = max(width_arcmin, height_arcmin)


# -------------------------------------------------------
# Automatic grid spacing
# -------------------------------------------------------

if field_size < 15:
    grid_step = 1 * u.arcmin
elif field_size < 40:
    grid_step = 2 * u.arcmin
elif field_size < 80:
    grid_step = 5 * u.arcmin
elif field_size < 180:
    grid_step = 10 * u.arcmin
else:
    grid_step = 20 * u.arcmin


# -------------------------------------------------------
# Grid
# -------------------------------------------------------

ax.coords.grid(color='yellow', linestyle=':', linewidth=0.8, alpha=0.7)

ax.coords[0].set_axislabel("Right Ascension (J2000)")
ax.coords[1].set_axislabel("Declination (J2000)")

ax.coords[0].set_major_formatter('hh:mm:ss')
ax.coords[1].set_major_formatter('dd:mm')

ax.coords[0].set_ticks(spacing=grid_step)
ax.coords[1].set_ticks(spacing=grid_step)

ax.coords[0].display_minor_ticks(True)
ax.coords[1].display_minor_ticks(True)


# -------------------------------------------------------
# Center coordinates
# -------------------------------------------------------

center = wcs.pixel_to_world(nx/2, ny/2)

ra_center = center.ra.to_string(unit=u.hour, sep=':', precision=1)

dec_center = center.dec.to_string(unit=u.deg, sep=':', precision=1, alwayssign=True)


# -------------------------------------------------------
# Pixel scale
# -------------------------------------------------------

try:
    scales = proj_plane_pixel_scales(wcs) * u.deg
    pixscale_x = scales[0].to(u.arcsec).value
    pixscale_y = scales[1].to(u.arcsec).value
    pixscale_txt = f'{pixscale_x:.2f}" × {pixscale_y:.2f}"/pix'
except Exception as e:
    pixscale_txt = None
    print(e)

# -------------------------------------------------------
# Information block
# -------------------------------------------------------

info_lines = [
    f"Center RA, Dec (J2000): {ra_center} {dec_center}",
    f"FOV: {width_arcmin:.1f}' × {height_arcmin:.1f}'"
]
if pixscale_txt:
    info_lines.append(f"Scale: {pixscale_txt}")

#ax.text(0.02, 0.98, "\n".join(info_lines), transform=ax.transAxes, fontsize=10, color='yellow', va='top', bbox=dict(facecolor='black', alpha=0.0, pad=6))
ax.set_title(" | ".join(info_lines), fontsize=10)

# -------------------------------------------------------
# Save
# -------------------------------------------------------

if png_file:
    plt.tight_layout()
    plt.savefig(png_file, dpi=300, bbox_inches='tight')
    print(f"Saved: {png_file}")

plt.show()
