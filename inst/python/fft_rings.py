#!/usr/bin/env python3
"""
Overlap-save 2D FFT annular ring extractor on 300m multi-band Float32 COGs.
Invoked by LandUnavailabilityR::lu_extract_fft_rings() via system2().
"""

import argparse
import csv
import math
import sys
import numpy as np
from osgeo import gdal
from scipy import fft as sp_fft

gdal.UseExceptions()

BAND_NAMES = [
    "slope",
    "ocean",
    "great_lakes",
    "inland_water",
    "wetlands",
    "ice_snow",
    "union_phys",
    "foreign_ca",
    "foreign_mx",
    "us_plus_water",
]


def parse_args():
    p = argparse.ArgumentParser(description="FFT annular ring land unavailability extractor")
    p.add_argument("--grid", required=True, help="Path to 300m multi-band Float32 COG")
    p.add_argument("--points", required=True, help="CSV with columns id,x,y")
    p.add_argument("--radii", default=None, help="Comma-separated radii in km (e.g. 5,10,20,...,100)")
    p.add_argument("--intervals", default=None, help="Comma-separated r_in:r_out pairs in km")
    p.add_argument("--out", required=True, help="Output CSV path")
    p.add_argument("--tile-size", type=int, default=4096, help="Overlap-save tile size (default 4096)")
    p.add_argument("--supersample", type=int, default=32, help="Boundary subpixel supersampling factor")
    p.add_argument("--workers", type=int, default=1, help="SciPy FFT worker count (default 1)")
    return p.parse_args()


def format_ring_label(r_in, r_out):
    def fmt(val):
        if abs(val - round(val)) < 1e-9:
            return f"{int(round(val)):02d}"
        return str(val).replace(".", "p")
    return f"ring_{fmt(r_in)}_{fmt(r_out)}km"


def parse_intervals(radii_str, intervals_str):
    if intervals_str:
        pairs = []
        for tok in intervals_str.split(","):
            tok = tok.strip()
            if not tok:
                continue
            parts = tok.split(":")
            if len(parts) != 2:
                raise ValueError(f"Invalid interval token: {tok}")
            r_in, r_out = float(parts[0]), float(parts[1])
            if r_in < 0 or r_out <= r_in:
                raise ValueError(f"Invalid interval bounds: {r_in}..{r_out}")
            pairs.append((r_in, r_out))
        if not pairs:
            raise ValueError("No valid intervals parsed from --intervals")
        return pairs
    if radii_str:
        vals = [float(x.strip()) for x in radii_str.split(",") if x.strip()]
        if len(vals) < 2:
            raise ValueError("--radii requires at least 2 values")
        for i in range(len(vals) - 1):
            if vals[i] < 0 or vals[i + 1] <= vals[i]:
                raise ValueError("--radii must be non-negative and strictly increasing")
        return [(vals[i], vals[i + 1]) for i in range(len(vals) - 1)]
    raise ValueError("Either --radii or --intervals must be provided")


def build_annulus_kernel(r_in_m, r_out_m, dx, dy, max_rad_px, supersample=32):
    """
    Build normalized (2*max_rad_px+1, 2*max_rad_px+1) float64 annulus kernel
    with exact subpixel area integration on boundary cells.
    """
    size = 2 * max_rad_px + 1
    offs = np.arange(-max_rad_px, max_rad_px + 1, dtype=np.float64)
    xs = offs * dx
    ys = offs * dy
    dist = np.hypot(ys[:, None], xs[None, :])

    h_diag = 0.5 * math.hypot(dx, dy)
    kernel = np.zeros((size, size), dtype=np.float64)

    # Strictly inside cells
    if r_in_m <= 0.0:
        inside = dist <= (r_out_m - h_diag)
        outside = dist >= (r_out_m + h_diag)
    else:
        inside = (dist >= (r_in_m + h_diag)) & (dist <= (r_out_m - h_diag))
        outside = (dist <= (r_in_m - h_diag)) | (dist >= (r_out_m + h_diag))

    kernel[inside] = 1.0
    boundary = ~(inside | outside)
    b_rows, b_cols = np.nonzero(boundary)

    if len(b_rows) > 0:
        sub_x = ((np.arange(supersample, dtype=np.float64) + 0.5) / supersample - 0.5) * dx
        sub_y = ((np.arange(supersample, dtype=np.float64) + 0.5) / supersample - 0.5) * dy
        # Process boundary cells in chunks to keep memory tiny
        r_in2 = r_in_m * r_in_m
        r_out2 = r_out_m * r_out_m
        chunk = 4096
        for start in range(0, len(b_rows), chunk):
            end = min(start + chunk, len(b_rows))
            cx = xs[b_cols[start:end]][:, None, None] + sub_x[None, None, :]
            cy = ys[b_rows[start:end]][:, None, None] + sub_y[None, :, None]
            d2 = cx * cx + cy * cy
            if r_in_m <= 0.0:
                hit = d2 <= r_out2
            else:
                hit = (d2 > r_in2) & (d2 <= r_out2)
            kernel[b_rows[start:end], b_cols[start:end]] = hit.mean(axis=(1, 2))

    k_sum = kernel.sum()
    if k_sum <= 0.0:
        raise ValueError(f"Annulus kernel ({r_in_m}, {r_out_m}) has zero mass")
    kernel /= k_sum
    return kernel


def resolve_band_indices(ds):
    desc_to_idx = {}
    for b in range(1, ds.RasterCount + 1):
        desc = (ds.GetRasterBand(b).GetDescription() or "").strip()
        if desc:
            desc_to_idx[desc] = b

    band_map = {}
    for pos, name in enumerate(BAND_NAMES, start=1):
        if name in desc_to_idx:
            band_map[name] = desc_to_idx[name]
        elif pos <= ds.RasterCount:
            band_map[name] = pos
        else:
            raise ValueError(f"Missing required band '{name}' in grid (count={ds.RasterCount})")
    return band_map


def read_points_csv(path):
    ids, xs, ys = [], [], []
    with open(path, "r", newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        for row in reader:
            ids.append(row["id"])
            xs.append(float(row["x"]))
            ys.append(float(row["y"]))
    return ids, np.asarray(xs, dtype=np.float64), np.asarray(ys, dtype=np.float64)


def read_padded_band(band, r_start, r_end, c_start, c_end, nrow, ncol):
    """
    Read global window [r_start:r_end, c_start:c_end] from GDAL band,
    zero-padding out-of-bounds areas and replacing NaNs with 0.0.
    """
    win_h = r_end - r_start
    win_w = c_end - c_start
    out = np.zeros((win_h, win_w), dtype=np.float64)

    src_r0 = max(0, r_start)
    src_r1 = min(nrow, r_end)
    src_c0 = max(0, c_start)
    src_c1 = min(ncol, c_end)

    if src_r0 >= src_r1 or src_c0 >= src_c1:
        return out

    arr = band.ReadAsArray(src_c0, src_r0, src_c1 - src_c0, src_r1 - src_r0).astype(np.float64)
    nodata = band.GetNoDataValue()
    if nodata is not None and not math.isnan(nodata):
        arr[arr == nodata] = 0.0
    np.nan_to_num(arr, copy=False, nan=0.0, posinf=1.0, neginf=0.0)

    dst_r0 = src_r0 - r_start
    dst_c0 = src_c0 - c_start
    out[dst_r0:dst_r0 + arr.shape[0], dst_c0:dst_c0 + arr.shape[1]] = arr
    return out


def bilinear_sample(grid, rf_local, cf_local):
    """
    Evaluate 2D grid at fractional coordinates (rf_local, cf_local) using
    bilinear interpolation, clamping boundary edge halves cleanly.
    """
    h, w = grid.shape
    if h == 1 and w == 1:
        return np.full(len(rf_local), grid[0, 0], dtype=np.float64)

    rf_c = np.clip(rf_local, 0.0, float(max(0, h - 1)))
    cf_c = np.clip(cf_local, 0.0, float(max(0, w - 1)))

    r0 = np.floor(rf_c).astype(np.int64)
    c0 = np.floor(cf_c).astype(np.int64)
    if h > 1:
        r0 = np.minimum(r0, h - 2)
    if w > 1:
        c0 = np.minimum(c0, w - 2)

    r1 = np.minimum(r0 + 1, h - 1)
    c1 = np.minimum(c0 + 1, w - 1)

    dr = rf_c - r0
    dc = cf_c - c0

    v00 = grid[r0, c0]
    v01 = grid[r0, c1]
    v10 = grid[r1, c0]
    v11 = grid[r1, c1]

    return (
        (1.0 - dr) * (1.0 - dc) * v00
        + (1.0 - dr) * dc * v01
        + dr * (1.0 - dc) * v10
        + dr * dc * v11
    )


def main():
    args = parse_args()
    intervals = parse_intervals(args.radii, args.intervals)
    ids, qx, qy = read_points_csv(args.points)
    n_pts = len(ids)

    ds = gdal.Open(args.grid, gdal.GA_ReadOnly)
    if ds is None:
        raise RuntimeError(f"Failed to open raster: {args.grid}")

    nrow = ds.RasterYSize
    ncol = ds.RasterXSize
    if nrow < 1 or ncol < 1:
        ds.Close()
        raise RuntimeError(f"Raster has invalid dimensions ({nrow}, {ncol}): {args.grid}")
    gt = ds.GetGeoTransform()
    dx = abs(gt[1])
    dy = abs(gt[5])
    if dx <= 0.0 or dy <= 0.0:
        ds.Close()
        raise RuntimeError(f"Raster has non-positive pixel resolution ({dx}, {dy}): {args.grid}")
    if abs(gt[2]) > 1e-12 or abs(gt[4]) > 1e-12:
        ds.Close()
        raise RuntimeError("Rotated rasters are not supported")
    if int(args.supersample) < 1:
        ds.Close()
        raise ValueError("--supersample must be >= 1")
    if int(args.tile_size) < 1:
        ds.Close()
        raise ValueError("--tile-size must be >= 1")

    band_map = resolve_band_indices(ds)

    if n_pts == 0:
        with open(args.out, "w", newline="", encoding="utf-8") as f:
            writer = csv.writer(f)
            writer.writerow([
                "id", "ring_label", "r_inner_km", "r_outer_km",
                "total_area_km2", "us_plus_water_area_km2",
                "slope_pct", "ocean_pct", "great_lakes_pct", "inland_water_pct",
                "water_pct", "wetlands_pct", "ice_snow_pct",
                "total_unavail_union_pct", "foreign_ca_pct", "foreign_mx_pct",
            ])
        ds.Close()
        return

    # Continuous pixel-center coordinates
    cf = (qx - gt[0]) / gt[1] - 0.5
    rf = (qy - gt[3]) / gt[5] - 0.5

    in_bounds = (cf >= -0.5) & (cf <= (ncol - 0.5)) & (rf >= -0.5) & (rf <= (nrow - 0.5))

    max_r_m = max(r_out for _, r_out in intervals) * 1000.0
    max_rad_px = int(math.ceil(max_r_m / min(dx, dy))) + 2
    k_size = 2 * max_rad_px + 1

    # Build normalized float64 annulus kernels
    kernels = [
        build_annulus_kernel(r_in * 1000.0, r_out * 1000.0, dx, dy, max_rad_px, args.supersample)
        for r_in, r_out in intervals
    ]

    # Assign in-bounds points to overlap-save tiles
    tile_sz = max(1, int(args.tile_size))
    tile_pts = {}
    for i in range(n_pts):
        if not in_bounds[i]:
            continue
        r_base = max(0, min(nrow - 1, int(math.floor(rf[i]))))
        c_base = max(0, min(ncol - 1, int(math.floor(cf[i]))))
        tr = r_base // tile_sz
        tc = c_base // tile_sz
        tile_pts.setdefault((tr, tc), []).append(i)

    n_rings = len(intervals)
    # Accumulate raw interpolated band fractions shape (n_pts, n_rings)
    raw_fracs = {bname: np.full((n_pts, n_rings), np.nan, dtype=np.float64) for bname in BAND_NAMES}

    fft_workers = int(args.workers)
    if fft_workers == 0 or fft_workers < -1:
        raise ValueError("--workers must be >= 1 or -1")

    # Group active tiles by (fft_h, fft_w) so kernel FFT cache holds at most 1 shape (<= 2.2 GB)
    shape_groups = {}
    for (tr, tc), pt_indices in tile_pts.items():
        r0 = tr * tile_sz
        r1 = min(nrow, r0 + tile_sz)
        c0 = tc * tile_sz
        c1 = min(ncol, c0 + tile_sz)

        # Include +1 pixel on bottom/right so bilinear interpolation never crosses tile edge
        out_r1 = min(nrow, r1 + 1)
        out_c1 = min(ncol, c1 + 1)
        out_h = out_r1 - r0
        out_w = out_c1 - c0

        in_r0 = r0 - max_rad_px
        in_r1 = out_r1 + max_rad_px
        in_c0 = c0 - max_rad_px
        in_c1 = out_c1 + max_rad_px
        in_h = in_r1 - in_r0
        in_w = in_c1 - in_c0

        fft_h = sp_fft.next_fast_len(in_h + k_size - 1)
        fft_w = sp_fft.next_fast_len(in_w + k_size - 1)
        shape_groups.setdefault((fft_h, fft_w), []).append((
            np.asarray(pt_indices, dtype=np.int64),
            r0, c0, out_h, out_w, in_r0, in_r1, in_c0, in_c1, in_h, in_w,
        ))

    for (fft_h, fft_w), group_tiles in shape_groups.items():
        k_ffts = []
        for kern in kernels:
            k_pad = np.zeros((fft_h, fft_w), dtype=np.float64)
            k_pad[:k_size, :k_size] = kern
            k_ffts.append(sp_fft.rfft2(k_pad, workers=fft_workers))

        win_pad = np.zeros((fft_h, fft_w), dtype=np.float64)
        for (pt_idx, r0, c0, out_h, out_w, in_r0, in_r1, in_c0, in_c1, in_h, in_w) in group_tiles:
            rf_loc = rf[pt_idx] - r0
            cf_loc = cf[pt_idx] - c0

            for bname in BAND_NAMES:
                band = ds.GetRasterBand(band_map[bname])
                win_pad.fill(0.0)
                win_pad[:in_h, :in_w] = read_padded_band(band, in_r0, in_r1, in_c0, in_c1, nrow, ncol)
                win_fft = sp_fft.rfft2(win_pad, workers=fft_workers)

                for k_idx, k_fft in enumerate(k_ffts):
                    conv = sp_fft.irfft2(win_fft * k_fft, s=(fft_h, fft_w), workers=fft_workers)
                    valid_conv = conv[2 * max_rad_px:2 * max_rad_px + out_h,
                                      2 * max_rad_px:2 * max_rad_px + out_w]
                    np.clip(valid_conv, 0.0, 1.0, out=valid_conv)
                    valid_conv[valid_conv < 1e-12] = 0.0
                    vals = bilinear_sample(valid_conv, rf_loc, cf_loc)
                    np.clip(vals, 0.0, 1.0, out=vals)
                    vals[vals < 1e-12] = 0.0
                    raw_fracs[bname][pt_idx, k_idx] = vals

        del k_ffts, win_pad

    ds.Close()
    ds = None

    # Write output CSV matching exact schema
    ring_labels = [format_ring_label(r_in, r_out) for r_in, r_out in intervals]
    ring_areas_km2 = [math.pi * (r_out * r_out - r_in * r_in) for r_in, r_out in intervals]

    def fmt_val(v):
        if v is None or math.isnan(v):
            return "NA"
        return f"{v:.10g}"

    with open(args.out, "w", newline="", encoding="utf-8") as f:
        writer = csv.writer(f)
        writer.writerow([
            "id", "ring_label", "r_inner_km", "r_outer_km",
            "total_area_km2", "us_plus_water_area_km2",
            "slope_pct", "ocean_pct", "great_lakes_pct", "inland_water_pct",
            "water_pct", "wetlands_pct", "ice_snow_pct",
            "total_unavail_union_pct", "foreign_ca_pct", "foreign_mx_pct",
        ])
        for i in range(n_pts):
            for k_idx, (r_in, r_out) in enumerate(intervals):
                tot_km2 = ring_areas_km2[k_idx] if in_bounds[i] else 0.0
                if not in_bounds[i]:
                    writer.writerow([
                        ids[i], ring_labels[k_idx], r_in, r_out,
                        "0", "0",
                        "NA", "NA", "NA", "NA", "NA", "NA", "NA", "NA", "NA", "NA"
                    ])
                    continue

                f_ca = float(raw_fracs["foreign_ca"][i, k_idx])
                f_mx = float(raw_fracs["foreign_mx"][i, k_idx])
                uspw = float(raw_fracs["us_plus_water"][i, k_idx])
                if math.isnan(uspw):
                    writer.writerow([
                        ids[i], ring_labels[k_idx], r_in, r_out,
                        fmt_val(tot_km2), "NA",
                        "NA", "NA", "NA", "NA", "NA", "NA", "NA", "NA",
                        "NA", "NA",
                    ])
                    continue

                uspw = max(0.0, min(1.0, uspw))
                uspw_km2 = tot_km2 * uspw
                ca_pct = float("nan") if math.isnan(f_ca) else min(100.0, max(0.0, 100.0 * f_ca))
                mx_pct = float("nan") if math.isnan(f_mx) else min(100.0, max(0.0, 100.0 * f_mx))

                if uspw < 1e-9 or uspw_km2 < 1e-9:
                    writer.writerow([
                        ids[i], ring_labels[k_idx], r_in, r_out,
                        fmt_val(tot_km2), fmt_val(uspw_km2),
                        "NA", "NA", "NA", "NA", "NA", "NA", "NA", "NA",
                        fmt_val(ca_pct), fmt_val(mx_pct),
                    ])
                else:
                    s_pct = min(100.0, max(0.0, 100.0 * float(raw_fracs["slope"][i, k_idx]) / uspw))
                    o_pct = min(100.0, max(0.0, 100.0 * float(raw_fracs["ocean"][i, k_idx]) / uspw))
                    g_pct = min(100.0, max(0.0, 100.0 * float(raw_fracs["great_lakes"][i, k_idx]) / uspw))
                    i_pct = min(100.0, max(0.0, 100.0 * float(raw_fracs["inland_water"][i, k_idx]) / uspw))
                    w_pct = min(100.0, max(0.0, o_pct + g_pct + i_pct))
                    wet_pct = min(100.0, max(0.0, 100.0 * float(raw_fracs["wetlands"][i, k_idx]) / uspw))
                    ice_pct = min(100.0, max(0.0, 100.0 * float(raw_fracs["ice_snow"][i, k_idx]) / uspw))
                    u_pct = min(100.0, max(0.0, 100.0 * float(raw_fracs["union_phys"][i, k_idx]) / uspw))
                    writer.writerow([
                        ids[i], ring_labels[k_idx], r_in, r_out,
                        fmt_val(tot_km2), fmt_val(uspw_km2),
                        fmt_val(s_pct), fmt_val(o_pct), fmt_val(g_pct), fmt_val(i_pct),
                        fmt_val(w_pct), fmt_val(wet_pct), fmt_val(ice_pct), fmt_val(u_pct),
                        fmt_val(ca_pct), fmt_val(mx_pct),
                    ])


if __name__ == "__main__":
    main()
