#!/usr/bin/env python3
"""
Master 30m ZSTD COG + 150m/300m Float32 COG builder for LandUnavailabilityR.
Implements:
  1. Ascending publicationDate DEM slope (Float32 BigTIFF -> pre-clamp QA -> UINT8).
  2. NLCD 2001/2011 RAT-stripped (15,15) pixel-aligned grids + pre-fill QA.
  3. 2-pass 512-row RLE Union-Find marine flood-fill + 5-tier topological partition.
  4. Halo-padded (>= 25px) tiled scipy.ndimage.distance_transform_edt interior fill.
  5. 4-bit physical LU COG (0..15, 20..23) + 7-state buildable COGs (2001, 2011).
  6. Optional native-longlat Step-A slope VRT with duplicate tile averaging.
  7. Exact 5x5 (150m) and 10x10 (300m) Float32 multi-band ZSTD COGs.
"""

import argparse
import csv
import json
import math
import os
import sys
import numpy as np
from osgeo import gdal, ogr, osr
from scipy import ndimage

gdal.UseExceptions()
ogr.UseExceptions()

LU_BAND_NAMES = [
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

BUILDABLE_BAND_NAMES = [
    "buildable_open",
    "dev_flat",
    "dev_steep",
    "park_open",
    "park_dev",
    "phys_unavail",
    "foreign",
]

FLAG_OCEAN = 1
FLAG_CA = 2
FLAG_MX = 4
FLAG_GL = 8

RUN_RES_CA = 2
RUN_RES_MX = 3
RUN_RES_GL = 4
RUN_RES_CA_MX = 5


def close_dataset(ds, label="", flush=True):
    """Explicitly flush (optional) and close a GDAL dataset, raising on failure."""
    if ds is None:
        return
    if flush:
        rc = ds.FlushCache()
        if rc != gdal.CE_None:
            raise RuntimeError(f"GDAL FlushCache() failed (rc={rc}) for {label}")
    c_rc = ds.Close()
    if c_rc not in (None, gdal.CE_None):
        raise RuntimeError(f"GDAL Close() failed (rc={c_rc}) for {label}")


def remove_if_exists(path):
    if path and os.path.exists(path):
        os.remove(path)


def verify_u8_cog_stripes(cog_path, nrow, ncol, expected_row_sums, valid_codes,
                          min_nonzero_row=None, label=""):
    """
    Post-COG integrity check on uint8 single-band COGs:
      - Verifies dimensions and valid code domain on top/middle/bottom (and >=106496) stripes.
      - Verifies exact parity with in-memory written row sums (catching silent tile truncation).
      - Explicitly asserts non-zero sums on expected non-zero rows and rows >= min_nonzero_row.
    """
    ds = gdal.Open(cog_path, gdal.GA_ReadOnly)
    if ds is None:
        raise RuntimeError(f"Post-COG check failed: cannot open {cog_path}")
    try:
        if ds.RasterYSize != nrow or ds.RasterXSize != ncol:
            raise RuntimeError(
                f"Post-COG shape mismatch for {label or cog_path}: "
                f"got ({ds.RasterYSize}, {ds.RasterXSize}), expected ({nrow}, {ncol})"
            )
        band = ds.GetRasterBand(1)
        valid_lut = np.zeros(256, dtype=bool)
        for c in valid_codes:
            valid_lut[int(c)] = True

        for r, exp_sum in sorted(expected_row_sums.items()):
            arr = band.ReadAsArray(0, int(r), ncol, 1)
            if arr is None or arr.shape != (1, ncol):
                raise RuntimeError(f"Post-COG read failed for {label or cog_path} at row {r}")
            if not valid_lut[arr].all():
                bad_vals = np.unique(arr[~valid_lut[arr]]).tolist()
                raise RuntimeError(
                    f"Post-COG invalid uint8 codes in {label or cog_path} at row {r}: {bad_vals}"
                )
            act_sum = int(arr.sum(dtype=np.int64))
            if act_sum != int(exp_sum):
                raise RuntimeError(
                    f"Post-COG stripe sum mismatch in {label or cog_path} at row {r}: "
                    f"actual={act_sum}, expected={exp_sum}"
                )
            if exp_sum > 0 and act_sum == 0:
                raise RuntimeError(
                    f"Post-COG zeroed stripe in {label or cog_path} at row {r}"
                )
            if min_nonzero_row is not None and r >= min_nonzero_row and act_sum == 0:
                raise RuntimeError(
                    f"Post-COG zeroed bottom stripe (row {r} >= {min_nonzero_row}) in {label or cog_path}"
                )
    finally:
        close_dataset(ds, cog_path, flush=False)


def verify_float_cog_stripes(cog_path, nrow, ncol, partition_bands, is_150m=False, label=""):
    """
    Post-COG integrity check on multi-band Float32 partition COGs:
      - Verifies finite [0, 1] values and sum(partition_bands) == 1.0 (non-zero!) across
        top/middle/bottom tile stripes (explicitly including row 16384 on 150m grids).
      - Also verifies sum(partition_bands) == 1.0 across 100% of pixels in the coarsest
        COG overview (if present) so no interior zeroed tile can escape detection.
    """
    ds = gdal.Open(cog_path, gdal.GA_ReadOnly)
    if ds is None:
        raise RuntimeError(f"Post-COG check failed: cannot open {cog_path}")
    try:
        if ds.RasterYSize != nrow or ds.RasterXSize != ncol:
            raise RuntimeError(
                f"Post-COG shape mismatch for {label or cog_path}: "
                f"got ({ds.RasterYSize}, {ds.RasterXSize}), expected ({nrow}, {ncol})"
            )
        nbands = ds.RasterCount
        check_rows = sorted(set(
            [0, nrow // 2, nrow - 1]
            + ([16384] if (is_150m and nrow > 16384) else [])
        ))
        for r in check_rows:
            part_sum = np.zeros((1, ncol), dtype=np.float64)
            for b_idx in range(1, nbands + 1):
                arr = ds.GetRasterBand(b_idx).ReadAsArray(0, int(r), ncol, 1).astype(np.float64)
                if not np.isfinite(arr).all():
                    raise RuntimeError(
                        f"Post-COG non-finite value in {label or cog_path} band {b_idx} row {r}"
                    )
                if (arr.min() < -1e-4) or (arr.max() > 1.0 + 1e-4):
                    raise RuntimeError(
                        f"Post-COG out-of-range [{arr.min():.6f}, {arr.max():.6f}] "
                        f"in {label or cog_path} band {b_idx} row {r}"
                    )
                if b_idx in partition_bands:
                    part_sum += arr
            max_err = float(np.max(np.abs(part_sum - 1.0)))
            if float(part_sum.sum()) <= 0.0 or max_err > 1e-4:
                raise RuntimeError(
                    f"Post-COG band-sum failure in {label or cog_path} at row {r}: "
                    f"min={part_sum.min():.6f}, max={part_sum.max():.6f}, max_err={max_err:.6f}"
                )

        ov_count = ds.GetRasterBand(1).GetOverviewCount()
        if ov_count > 0:
            ov_idx = ov_count - 1
            ov_sum = None
            for b_idx in partition_bands:
                ov_arr = ds.GetRasterBand(b_idx).GetOverview(ov_idx).ReadAsArray().astype(np.float64)
                if not np.isfinite(ov_arr).all():
                    raise RuntimeError(
                        f"Post-COG non-finite overview value in {label or cog_path} band {b_idx}"
                    )
                ov_sum = ov_arr if ov_sum is None else (ov_sum + ov_arr)
            ov_err = float(np.max(np.abs(ov_sum - 1.0)))
            if float(ov_sum.sum()) <= 0.0 or ov_err > 1e-4:
                raise RuntimeError(
                    f"Post-COG overview[{ov_idx}] band-sum failure in {label or cog_path}: "
                    f"min={ov_sum.min():.6f}, max={ov_sum.max():.6f}, max_err={ov_err:.6f}"
                )
    finally:
        close_dataset(ds, cog_path, flush=False)


def parse_args():
    p = argparse.ArgumentParser(description="Build LandUnavailabilityR master COGs")
    p.add_argument("--config", required=True, help="Path to JSON build config")
    return p.parse_args()


def create_tiled_tif(path, ncol, nrow, nbands, dtype, gt, srs_wkt, predictor=None):
    drv = gdal.GetDriverByName("GTiff")
    opts = [
        "TILED=YES",
        "BLOCKXSIZE=512",
        "BLOCKYSIZE=512",
        "COMPRESS=ZSTD",
        "BIGTIFF=YES",
    ]
    if predictor is not None:
        opts.append(f"PREDICTOR={predictor}")
    ds = drv.Create(path, ncol, nrow, nbands, dtype, options=opts)
    ds.SetGeoTransform(gt)
    ds.SetProjection(srs_wkt)
    return ds


def translate_to_cog(src_path, dst_path, is_float=False):
    opts = [
        "BLOCKSIZE=512",
        "COMPRESS=ZSTD",
        "BIGTIFF=YES",
    ]
    if is_float:
        opts.extend(["PREDICTOR=3", "OVERVIEW_RESAMPLING=AVERAGE"])
    else:
        opts.extend(["OVERVIEW_RESAMPLING=NEAREST"])

    t_opts = gdal.TranslateOptions(
        format="COG",
        noData="none",
        creationOptions=opts,
    )
    ds = gdal.Translate(dst_path, src_path, options=t_opts)
    close_dataset(ds, dst_path)
    ds = None


def rasterize_gpkg_mask(gpkg_path, out_path, ncol, nrow, gt, srs_wkt):
    ds = create_tiled_tif(out_path, ncol, nrow, 1, gdal.GDT_Byte, gt, srs_wkt)
    band = ds.GetRasterBand(1)
    band.Fill(0)
    if gpkg_path and os.path.exists(gpkg_path):
        vec = ogr.Open(gpkg_path)
        if vec is not None:
            lyr = vec.GetLayer(0)
            if lyr.GetFeatureCount() > 0:
                gdal.RasterizeLayer(ds, [1], lyr, burn_values=[1])
            vec = None
    close_dataset(ds, out_path)
    ds = None


def build_dem_slope(cfg, ncol, nrow, gt, srs_wkt):
    work_dir = cfg["work_dir"]
    xmin, xmax, ymin, ymax = cfg["grid_extent"]
    res = float(cfg["grid_res"])

    dem_vrt = os.path.join(work_dir, "dem_mosaic.vrt")
    dem_5070 = os.path.join(work_dir, "dem_5070.tif")
    slope_f32 = os.path.join(work_dir, "dem_slope_f32.tif")
    slope_u8_raw = os.path.join(work_dir, "dem_slope_u8_raw.tif")

    ds_vrt = gdal.BuildVRT(dem_vrt, cfg["dem_files_sorted"])
    close_dataset(ds_vrt, dem_vrt)
    ds_vrt = None

    warp_opts = gdal.WarpOptions(
        dstSRS="EPSG:5070",
        outputBounds=[xmin, ymin, xmax, ymax],
        xRes=res,
        yRes=res,
        resampleAlg="cubic",
        outputType=gdal.GDT_Float32,
        dstNodata=-9999.0,
        multithread=True,
        creationOptions=[
            "TILED=YES", "BLOCKXSIZE=512", "BLOCKYSIZE=512",
            "COMPRESS=ZSTD", "PREDICTOR=3", "BIGTIFF=YES"
        ],
    )
    ds_w = gdal.Warp(dem_5070, dem_vrt, options=warp_opts)
    close_dataset(ds_w, dem_5070)
    ds_w = None

    dem_opts = gdal.DEMProcessingOptions(
        slopeFormat="percent",
        computeEdges=True,
        creationOptions=[
            "TILED=YES", "BLOCKXSIZE=512", "BLOCKYSIZE=512",
            "COMPRESS=ZSTD", "PREDICTOR=3", "BIGTIFF=YES"
        ],
    )
    ds_s = gdal.DEMProcessing(slope_f32, dem_5070, "slope", options=dem_opts)
    close_dataset(ds_s, slope_f32)
    ds_s = None
    remove_if_exists(dem_5070)

    # Pre-clamp CONUS void QA scan + clamp & UINT8 encode
    ds_sf32 = gdal.Open(slope_f32, gdal.GA_ReadOnly)
    ds_us = gdal.Open(os.path.join(work_dir, "mask_us_state.tif"), gdal.GA_ReadOnly)
    ds_out = create_tiled_tif(slope_u8_raw, ncol, nrow, 1, gdal.GDT_Byte, gt, srs_wkt)

    b_sf32 = ds_sf32.GetRasterBand(1)
    b_us = ds_us.GetRasterBand(1)
    b_out = ds_out.GetRasterBand(1)

    void_count = 0
    void_locs = []
    block_h = 512

    for r0 in range(0, nrow, block_h):
        bh = min(block_h, nrow - r0)
        s_blk = b_sf32.ReadAsArray(0, r0, ncol, bh).astype(np.float32)
        u_blk = b_us.ReadAsArray(0, r0, ncol, bh)

        void_mask = (u_blk == 1) & (np.isnan(s_blk) | (s_blk <= -9999.0))
        vc = int(void_mask.sum())
        if vc > 0:
            void_count += vc
            if len(void_locs) < 100:
                vr, vc_idx = np.nonzero(void_mask)
                for k in range(min(len(vr), 100 - len(void_locs))):
                    rr = int(r0 + vr[k])
                    cc = int(vc_idx[k])
                    void_locs.append({
                        "row": rr,
                        "col": cc,
                        "x": float(gt[0] + (cc + 0.5) * gt[1]),
                        "y": float(gt[3] + (rr + 0.5) * gt[5]),
                    })

        s_clean = np.where(np.isnan(s_blk) | (s_blk < 0.0), 0.0, s_blk)
        code = np.minimum(250, np.ceil(2.0 * s_clean)).astype(np.uint8)
        b_out.WriteArray(code, 0, r0)

    close_dataset(ds_out, slope_u8_raw)
    close_dataset(ds_sf32, slope_f32, flush=False)
    close_dataset(ds_us, "mask_us_state.tif", flush=False)
    ds_sf32 = ds_us = ds_out = None
    remove_if_exists(slope_f32)
    return slope_u8_raw, void_count, void_locs


def build_clean_nlcd(nlcd_files, out_path, us_mask_path, cfg, ncol, nrow, gt, srs_wkt):
    xmin, xmax, ymin, ymax = cfg["grid_extent"]
    res = float(cfg["grid_res"])

    gdal.SetConfigOption("GDAL_PAM_ENABLED", "NO")
    try:
        vrt_path = out_path + ".vrt"
        ds_vrt = gdal.BuildVRT(vrt_path, nlcd_files)
        close_dataset(ds_vrt, vrt_path)
        ds_vrt = None

        warp_opts = gdal.WarpOptions(
            dstSRS="EPSG:5070",
            outputBounds=[xmin, ymin, xmax, ymax],
            xRes=res,
            yRes=res,
            resampleAlg="near",
            outputType=gdal.GDT_Byte,
            dstNodata=0,
            multithread=True,
            creationOptions=[
                "PROFILE=GeoTIFF",
                "TILED=YES", "BLOCKXSIZE=512", "BLOCKYSIZE=512",
                "COMPRESS=ZSTD", "BIGTIFF=YES"
            ],
        )
        ds_w = gdal.Warp(out_path, vrt_path, options=warp_opts)
        ds_w.GetRasterBand(1).DeleteNoDataValue()
        close_dataset(ds_w, out_path)
        ds_w = None
    finally:
        gdal.SetConfigOption("GDAL_PAM_ENABLED", "YES")

    # Tabulate pre-fill CONUS NLCD code distribution
    ds_n = gdal.Open(out_path, gdal.GA_ReadOnly)
    ds_us = gdal.Open(us_mask_path, gdal.GA_ReadOnly)
    b_n = ds_n.GetRasterBand(1)
    b_us = ds_us.GetRasterBand(1)
    counts = np.zeros(256, dtype=np.int64)
    block_h = 512
    for r0 in range(0, nrow, block_h):
        bh = min(block_h, nrow - r0)
        n_blk = b_n.ReadAsArray(0, r0, ncol, bh)
        u_blk = b_us.ReadAsArray(0, r0, ncol, bh)
        vals = n_blk[u_blk == 1]
        if vals.size > 0:
            counts += np.bincount(vals, minlength=256)
    close_dataset(ds_n, out_path, flush=False)
    close_dataset(ds_us, us_mask_path, flush=False)
    ds_n = ds_us = None

    dist = {str(k): int(v) for k, v in enumerate(counts) if v > 0}
    return dist


def accumulate_coarse_counts(mask_blk, r0, ds_fac, cnt_grid):
    """Accumulate True counts from a (bh, ncol) boolean block into coarse cnt_grid."""
    if not mask_blk.any():
        return
    bh, ncol = mask_blk.shape
    if ds_fac == 1:
        cnt_grid[r0:r0 + bh, :] += mask_blk.astype(cnt_grid.dtype)
        return
    coarse_w = cnt_grid.shape[1]
    pad_w = coarse_w * ds_fac - ncol
    if pad_w > 0:
        m_pad = np.pad(mask_blk, ((0, 0), (0, pad_w)), mode="constant", constant_values=False)
    else:
        m_pad = mask_blk
    row_col_sums = m_pad.reshape(bh, coarse_w, ds_fac).sum(axis=2, dtype=cnt_grid.dtype)
    r_end = r0 + bh
    r_cur = r0
    while r_cur < r_end:
        cr = r_cur // ds_fac
        next_boundary = min(r_end, (cr + 1) * ds_fac)
        cnt_grid[cr] += row_col_sums[r_cur - r0:next_boundary - r0].sum(axis=0, dtype=cnt_grid.dtype)
        r_cur = next_boundary


def run_streaming_rle_flood_fill(us_path, ca_path, mx_path, gl_path, nrow, ncol, res=30.0, edt_ds_fac=None):
    """
    2-pass 512-row streaming RLE Union-Find over
      walkable = !in_us_state & !in_ca_mx_land & !in_great_lakes_water
    tracking 4 bit flags per component root:
      - FLAG_OCEAN: touches image outer borders (ocean edges)
      - FLAG_CA / FLAG_MX / FLAG_GL: 4-adjacent to effective CA / MX / GL masks
        (preserving 1-row overlap across every 512-row block seam).
    For remaining isolated (F, F, F) non-ocean components, computes a fast coarse
    (300m on large CONUS grids, native on tiny grids) Euclidean distance transform
    over {ocean (21), great_lakes (20), foreign_ca (22), foreign_mx (23)}.
    Returns (ocean_runs_by_row, res_runs_by_row, nearest_grid, ds_fac).
    """
    ds_us = gdal.Open(us_path, gdal.GA_ReadOnly)
    ds_ca = gdal.Open(ca_path, gdal.GA_ReadOnly)
    ds_mx = gdal.Open(mx_path, gdal.GA_ReadOnly)
    ds_gl = gdal.Open(gl_path, gdal.GA_ReadOnly)

    b_us = ds_us.GetRasterBand(1)
    b_ca = ds_ca.GetRasterBand(1)
    b_mx = ds_mx.GetRasterBand(1)
    b_gl = ds_gl.GetRasterBand(1)

    if edt_ds_fac is not None:
        ds_fac = max(1, int(edt_ds_fac))
    else:
        ds_fac = 1 if max(nrow, ncol) <= 2048 else max(1, int(round(300.0 / float(res))))
    coarse_h = (nrow + ds_fac - 1) // ds_fac
    coarse_w = (ncol + ds_fac - 1) // ds_fac
    if ds_fac <= 15:
        cnt_dtype = np.uint8
    elif ds_fac <= 255:
        cnt_dtype = np.uint16
    else:
        cnt_dtype = np.uint32
    ca_cnt = np.zeros((coarse_h, coarse_w), dtype=cnt_dtype)
    mx_cnt = np.zeros((coarse_h, coarse_w), dtype=cnt_dtype)
    gl_cnt = np.zeros((coarse_h, coarse_w), dtype=cnt_dtype)

    parent = []
    root_flags = bytearray()
    run_c0 = []
    run_c1 = []
    row_run_ranges = []  # (start_idx, end_idx) per row

    def uf_find(x):
        p = parent
        root = x
        while p[root] != root:
            root = p[root]
        while p[x] != root:
            nxt = p[x]
            p[x] = root
            x = nxt
        return root

    def uf_union(a, b):
        ra = uf_find(a)
        rb = uf_find(b)
        if ra == rb:
            return
        # Attach higher index to lower index
        if ra > rb:
            ra, rb = rb, ra
        parent[rb] = ra
        root_flags[ra] |= root_flags[rb]

    prev_ids = []
    prev_c0 = []
    prev_c1 = []
    prev_ca_row = None
    prev_mx_row = None
    prev_gl_row = None
    block_h = 512

    for r0 in range(0, nrow, block_h):
        bh = min(block_h, nrow - r0)
        us_blk = b_us.ReadAsArray(0, r0, ncol, bh)
        ca_blk = b_ca.ReadAsArray(0, r0, ncol, bh)
        mx_blk = b_mx.ReadAsArray(0, r0, ncol, bh)
        gl_blk = b_gl.ReadAsArray(0, r0, ncol, bh)

        us_m = (us_blk == 1)
        ca_m = (~us_m) & (ca_blk == 1)
        mx_m = (~us_m) & (~ca_m) & (mx_blk == 1)
        gl_m = (~us_m) & (~ca_m) & (~mx_m) & (gl_blk == 1)
        walk_blk = (~us_m) & (~ca_m) & (~mx_m) & (~gl_m)

        accumulate_coarse_counts(ca_m, r0, ds_fac, ca_cnt)
        accumulate_coarse_counts(mx_m, r0, ds_fac, mx_cnt)
        accumulate_coarse_counts(gl_m, r0, ds_fac, gl_cnt)

        # Peek 1 row below block seam (r0 + bh) for vertical 4-adjacency
        if r0 + bh < nrow:
            us_n = b_us.ReadAsArray(0, r0 + bh, ncol, 1)[0] == 1
            ca_n = (~us_n) & (b_ca.ReadAsArray(0, r0 + bh, ncol, 1)[0] == 1)
            mx_n = (~us_n) & (~ca_n) & (b_mx.ReadAsArray(0, r0 + bh, ncol, 1)[0] == 1)
            gl_n = (~us_n) & (~ca_n) & (~mx_n) & (b_gl.ReadAsArray(0, r0 + bh, ncol, 1)[0] == 1)
        else:
            ca_n = mx_n = gl_n = None

        ca_row_any = ca_m.any(axis=1)
        mx_row_any = mx_m.any(axis=1)
        gl_row_any = gl_m.any(axis=1)
        prev_ca_any = bool(prev_ca_row.any()) if prev_ca_row is not None else False
        prev_mx_any = bool(prev_mx_row.any()) if prev_mx_row is not None else False
        prev_gl_any = bool(prev_gl_row.any()) if prev_gl_row is not None else False
        next_ca_any = bool(ca_n.any()) if ca_n is not None else False
        next_mx_any = bool(mx_n.any()) if mx_n is not None else False
        next_gl_any = bool(gl_n.any()) if gl_n is not None else False

        for local_r in range(bh):
            global_r = r0 + local_r
            row_b = walk_blk[local_r]
            if not row_b.any():
                row_run_ranges.append((0, 0))
                prev_ids = []
                prev_c0 = []
                prev_c1 = []
                continue

            padded = np.empty(ncol + 2, dtype=np.int8)
            padded[0] = 0
            padded[1:-1] = row_b.view(np.int8)
            padded[-1] = 0
            diffs = np.diff(padded)
            starts = np.flatnonzero(diffs == 1)
            ends = np.flatnonzero(diffs == -1)

            start_run_id = len(parent)
            n_runs = len(starts)
            curr_ids = list(range(start_run_id, start_run_id + n_runs))
            curr_c0 = starts.tolist()
            curr_c1 = ends.tolist()

            has_ca_a = prev_ca_any if local_r == 0 else bool(ca_row_any[local_r - 1])
            has_ca_c = bool(ca_row_any[local_r])
            has_ca_b = next_ca_any if local_r == bh - 1 else bool(ca_row_any[local_r + 1])
            check_ca = has_ca_a or has_ca_c or has_ca_b

            has_mx_a = prev_mx_any if local_r == 0 else bool(mx_row_any[local_r - 1])
            has_mx_c = bool(mx_row_any[local_r])
            has_mx_b = next_mx_any if local_r == bh - 1 else bool(mx_row_any[local_r + 1])
            check_mx = has_mx_a or has_mx_c or has_mx_b

            has_gl_a = prev_gl_any if local_r == 0 else bool(gl_row_any[local_r - 1])
            has_gl_c = bool(gl_row_any[local_r])
            has_gl_b = next_gl_any if local_r == bh - 1 else bool(gl_row_any[local_r + 1])
            check_gl = has_gl_a or has_gl_c or has_gl_b

            above_ca = (prev_ca_row if local_r == 0 else ca_m[local_r - 1]) if has_ca_a else None
            curr_ca = ca_m[local_r] if has_ca_c else None
            below_ca = (ca_n if local_r == bh - 1 else ca_m[local_r + 1]) if has_ca_b else None

            above_mx = (prev_mx_row if local_r == 0 else mx_m[local_r - 1]) if has_mx_a else None
            curr_mx = mx_m[local_r] if has_mx_c else None
            below_mx = (mx_n if local_r == bh - 1 else mx_m[local_r + 1]) if has_mx_b else None

            above_gl = (prev_gl_row if local_r == 0 else gl_m[local_r - 1]) if has_gl_a else None
            curr_gl = gl_m[local_r] if has_gl_c else None
            below_gl = (gl_n if local_r == bh - 1 else gl_m[local_r + 1]) if has_gl_b else None

            row_edge = (global_r == 0) or (global_r == nrow - 1)
            for idx_k in range(n_runs):
                rid = curr_ids[idx_k]
                c_s = curr_c0[idx_k]
                c_e = curr_c1[idx_k]
                parent.append(rid)
                run_c0.append(c_s)
                run_c1.append(c_e)
                fl = FLAG_OCEAN if (row_edge or (c_s == 0) or (c_e == ncol)) else 0
                if not fl:
                    if check_ca and (
                        (has_ca_c and ((c_s > 0 and curr_ca[c_s - 1]) or (c_e < ncol and curr_ca[c_e])))
                        or (has_ca_a and above_ca[c_s:c_e].any())
                        or (has_ca_b and below_ca[c_s:c_e].any())
                    ):
                        fl |= FLAG_CA
                    if check_mx and (
                        (has_mx_c and ((c_s > 0 and curr_mx[c_s - 1]) or (c_e < ncol and curr_mx[c_e])))
                        or (has_mx_a and above_mx[c_s:c_e].any())
                        or (has_mx_b and below_mx[c_s:c_e].any())
                    ):
                        fl |= FLAG_MX
                    if check_gl and (
                        (has_gl_c and ((c_s > 0 and curr_gl[c_s - 1]) or (c_e < ncol and curr_gl[c_e])))
                        or (has_gl_a and above_gl[c_s:c_e].any())
                        or (has_gl_b and below_gl[c_s:c_e].any())
                    ):
                        fl |= FLAG_GL
                root_flags.append(fl)

            # Two-pointer 4-connected overlap merge with previous row
            pi = 0
            ci = 0
            np_len = len(prev_ids)
            while pi < np_len and ci < n_runs:
                if prev_c1[pi] <= curr_c0[ci]:
                    pi += 1
                elif curr_c1[ci] <= prev_c0[pi]:
                    ci += 1
                else:
                    uf_union(prev_ids[pi], curr_ids[ci])
                    if prev_c1[pi] <= curr_c1[ci]:
                        pi += 1
                    else:
                        ci += 1

            row_run_ranges.append((start_run_id, start_run_id + n_runs))
            prev_ids = curr_ids
            prev_c0 = curr_c0
            prev_c1 = curr_c1

        # Retain trailing row (r0 + bh - 1) for vertical 4-adjacency across the next block seam
        prev_ca_row = ca_m[-1].copy()
        prev_mx_row = mx_m[-1].copy()
        prev_gl_row = gl_m[-1].copy()

    close_dataset(ds_us, us_path, flush=False)
    close_dataset(ds_ca, ca_path, flush=False)
    close_dataset(ds_mx, mx_path, flush=False)
    close_dataset(ds_gl, gl_path, flush=False)
    ds_us = ds_ca = ds_mx = ds_gl = None

    # Resolve ocean and topological residual classes per row
    ocean_runs_by_row = []
    res_runs_by_row = []
    has_isolated_res = False
    for r in range(nrow):
        s_idx, e_idx = row_run_ranges[r]
        if s_idx == e_idx:
            ocean_runs_by_row.append(None)
            res_runs_by_row.append(None)
            continue
        o_runs = []
        r_runs = []
        for rid in range(s_idx, e_idx):
            fl = root_flags[uf_find(rid)]
            if fl & FLAG_OCEAN:
                o_runs.append((run_c0[rid], run_c1[rid]))
            else:
                t_ca = bool(fl & FLAG_CA)
                t_mx = bool(fl & FLAG_MX)
                t_gl = bool(fl & FLAG_GL)
                if t_ca and not t_mx:
                    r_runs.append((run_c0[rid], run_c1[rid], RUN_RES_CA))
                elif t_mx and not t_ca:
                    r_runs.append((run_c0[rid], run_c1[rid], RUN_RES_MX))
                elif t_gl and not t_ca and not t_mx:
                    r_runs.append((run_c0[rid], run_c1[rid], RUN_RES_GL))
                elif t_ca and t_mx:
                    r_runs.append((run_c0[rid], run_c1[rid], RUN_RES_CA_MX))
                else:
                    has_isolated_res = True
        ocean_runs_by_row.append(o_runs if o_runs else None)
        res_runs_by_row.append(r_runs if r_runs else None)

    nearest_grid = None
    if has_isolated_res:
        oc_cnt = np.zeros((coarse_h, coarse_w), dtype=cnt_dtype)
        for r in range(nrow):
            runs = ocean_runs_by_row[r]
            if runs is None:
                continue
            if ds_fac == 1:
                for cs, ce in runs:
                    oc_cnt[r, cs:ce] = 1
            else:
                cr = r // ds_fac
                row_cnt = oc_cnt[cr]
                for cs, ce in runs:
                    cc0 = cs // ds_fac
                    cc1 = (ce - 1) // ds_fac
                    if cc0 == cc1:
                        row_cnt[cc0] += (ce - cs)
                    else:
                        row_cnt[cc0] += (cc0 + 1) * ds_fac - cs
                        if cc0 + 1 < cc1:
                            row_cnt[cc0 + 1:cc1] += ds_fac
                        row_cnt[cc1] += ce - cc1 * ds_fac

        seed_grid = np.zeros((coarse_h, coarse_w), dtype=np.uint8)
        best_cnt = np.zeros((coarse_h, coarse_w), dtype=cnt_dtype)
        for code_val, cnt_arr in ((21, oc_cnt), (20, gl_cnt), (22, ca_cnt), (23, mx_cnt)):
            win = cnt_arr > best_cnt
            seed_grid[win] = code_val
            best_cnt[win] = cnt_arr[win]
        del oc_cnt, ca_cnt, mx_cnt, gl_cnt, best_cnt

        if np.any(seed_grid > 0):
            edt_idx = ndimage.distance_transform_edt(
                seed_grid == 0, return_distances=False, return_indices=True
            )
            nearest_grid = seed_grid[edt_idx[0], edt_idx[1]]
            del edt_idx
        del seed_grid
    else:
        del ca_cnt, mx_cnt, gl_cnt

    return ocean_runs_by_row, res_runs_by_row, nearest_grid, ds_fac


def fill_interior_nlcd_edt(nlcd_src_path, us_path, nlcd_filled_path, nrow, ncol, gt, srs_wkt, halo=64, tile_sz=2048):
    """
    Fill interior in_us_state & NLCD == 0 slivers EXCLUSIVELY via halo-padded (>=25px)
    tiled scipy.ndimage.distance_transform_edt(..., return_distances=False, return_indices=True).
    """
    ds_n = gdal.Open(nlcd_src_path, gdal.GA_ReadOnly)
    ds_us = gdal.Open(us_path, gdal.GA_ReadOnly)
    ds_out = create_tiled_tif(nlcd_filled_path, ncol, nrow, 1, gdal.GDT_Byte, gt, srs_wkt)

    b_n = ds_n.GetRasterBand(1)
    b_us = ds_us.GetRasterBand(1)
    b_out = ds_out.GetRasterBand(1)

    fill_count = 0
    for r0 in range(0, nrow, tile_sz):
        r1 = min(nrow, r0 + tile_sz)
        th = r1 - r0
        for c0 in range(0, ncol, tile_sz):
            c1 = min(ncol, c0 + tile_sz)
            tw = c1 - c0

            n_tile = b_n.ReadAsArray(c0, r0, tw, th)
            u_tile = b_us.ReadAsArray(c0, r0, tw, th)
            need = (u_tile == 1) & (n_tile == 0)
            n_need = int(need.sum())
            if n_need == 0:
                b_out.WriteArray(n_tile, c0, r0)
                continue

            hr0 = max(0, r0 - halo)
            hr1 = min(nrow, r1 + halo)
            hc0 = max(0, c0 - halo)
            hc1 = min(ncol, c1 + halo)

            win = b_n.ReadAsArray(hc0, hr0, hc1 - hc0, hr1 - hr0)
            if np.any(win > 0):
                indices = ndimage.distance_transform_edt(
                    win == 0, return_distances=False, return_indices=True
                )
                filled_win = win[indices[0], indices[1]]
                core = filled_win[(r0 - hr0):(r1 - hr0), (c0 - hc0):(c1 - hc0)]
                out_tile = np.where(need, core, n_tile)
            else:
                # Far offshore US territorial water beyond halo of any NLCD pixel -> 11 (open water)
                out_tile = np.where(need, np.uint8(11), n_tile)

            fill_count += n_need
            b_out.WriteArray(out_tile, c0, r0)

    close_dataset(ds_out, nlcd_filled_path)
    close_dataset(ds_n, nlcd_src_path, flush=False)
    close_dataset(ds_us, us_path, flush=False)
    ds_n = ds_us = ds_out = None
    return fill_count


def encode_buildable_class(nlcd_arr, phys_arr, slope_arr, park_arr):
    """
    Strict precedence:
      foreign(6) > phys_unavail(5) > park_dev(4) > park_open(3) >
      dev_steep(2) > dev_flat(1) > buildable_open(0)
    """
    is_foreign = (phys_arr == 22) | (phys_arr == 23)
    is_dev = (nlcd_arr >= 21) & (nlcd_arr <= 24)
    is_steep = (slope_arr >= 31) & (slope_arr <= 250)
    is_water_wet_ice = (
        (phys_arr == 20)
        | (phys_arr == 21)
        | (nlcd_arr == 11)
        | (nlcd_arr == 12)
        | (nlcd_arr == 90)
        | (nlcd_arr == 95)
    )
    is_phys_unavail = is_water_wet_ice | ((~is_dev) & is_steep)
    is_park = park_arr == 1

    out = np.zeros(nlcd_arr.shape, dtype=np.uint8)
    out[is_dev & (~is_steep)] = 1
    out[is_dev & is_steep] = 2
    out[is_park & (~is_dev)] = 3
    out[is_park & is_dev] = 4
    out[is_phys_unavail] = 5
    out[is_foreign] = 6
    return out


def build_master_products(cfg, ncol, nrow, gt, srs_wkt, slope_raw_path,
                          nlcd11_filled_path, nlcd01_filled_path,
                          us_path, ca_path, mx_path, gl_path, park_path,
                          flood_res):
    ocean_runs_by_row, res_runs_by_row, nearest_grid, ds_fac = flood_res
    work_dir = cfg["work_dir"]
    out_dir = cfg["out_dir"]

    tmp_slope = os.path.join(work_dir, "tmp_master_dem_slope.tif")
    tmp_phys = os.path.join(work_dir, "tmp_master_lu_phys.tif")
    tmp_b01 = os.path.join(work_dir, "tmp_master_buildable_2001.tif")
    tmp_b11 = os.path.join(work_dir, "tmp_master_buildable_2011.tif")

    ds_out_slope = create_tiled_tif(tmp_slope, ncol, nrow, 1, gdal.GDT_Byte, gt, srs_wkt)
    ds_out_phys = create_tiled_tif(tmp_phys, ncol, nrow, 1, gdal.GDT_Byte, gt, srs_wkt)
    ds_out_b01 = create_tiled_tif(tmp_b01, ncol, nrow, 1, gdal.GDT_Byte, gt, srs_wkt)
    ds_out_b11 = create_tiled_tif(tmp_b11, ncol, nrow, 1, gdal.GDT_Byte, gt, srs_wkt)

    ds_s = gdal.Open(slope_raw_path, gdal.GA_ReadOnly)
    ds_n11 = gdal.Open(nlcd11_filled_path, gdal.GA_ReadOnly)
    ds_n01 = gdal.Open(nlcd01_filled_path, gdal.GA_ReadOnly)
    ds_us = gdal.Open(us_path, gdal.GA_ReadOnly)
    ds_ca = gdal.Open(ca_path, gdal.GA_ReadOnly)
    ds_mx = gdal.Open(mx_path, gdal.GA_ReadOnly)
    ds_gl = gdal.Open(gl_path, gdal.GA_ReadOnly)
    ds_pk = gdal.Open(park_path, gdal.GA_ReadOnly)

    srs_5070 = osr.SpatialReference()
    srs_5070.ImportFromEPSG(5070)
    srs_4326 = osr.SpatialReference()
    srs_4326.ImportFromEPSG(4326)
    srs_4326.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    ct_to_4326 = osr.CoordinateTransformation(srs_5070, srs_4326)

    marine_count = 0
    res_ca_count = 0
    res_mx_count = 0
    res_gl_count = 0
    res_ocean_count = 0

    check_rows_30m = sorted(set(
        [0, nrow // 2, nrow - 1]
        + ([106496] if nrow > 106496 else [])
    ))
    exp_sums_slope = {}
    exp_sums_phys = {}
    exp_sums_b01 = {}
    exp_sums_b11 = {}

    block_h = 512

    for r0 in range(0, nrow, block_h):
        bh = min(block_h, nrow - r0)
        s_blk = ds_s.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        n11_blk = ds_n11.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        n01_blk = ds_n01.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        us_blk = ds_us.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        ca_blk = ds_ca.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        mx_blk = ds_mx.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        gl_blk = ds_gl.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        pk_blk = ds_pk.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)

        marine_blk = np.zeros((bh, ncol), dtype=bool)
        for lr in range(bh):
            runs = ocean_runs_by_row[r0 + lr]
            if runs is not None:
                for cs, ce in runs:
                    marine_blk[lr, cs:ce] = True
        marine_count += int(marine_blk.sum())

        # 5-tier topological partition
        is_us = us_blk == 1
        is_ca = (~is_us) & (ca_blk == 1)
        is_mx = (~is_us) & (~is_ca) & (mx_blk == 1)
        is_gl = (~is_us) & (~is_ca) & (~is_mx) & (gl_blk == 1)
        is_oc = (~is_us) & (~is_ca) & (~is_mx) & (~is_gl) & marine_blk

        is_tier5 = (~is_us) & (~is_ca) & (~is_mx) & (~is_gl) & (~is_oc)
        is_ext_us = is_tier5 & (
            ((n11_blk > 0) & (n11_blk != 11))
            | ((n01_blk > 0) & (n01_blk != 11) & (n11_blk > 0))
        )
        is_res_gap = is_tier5 & (~is_ext_us)

        is_us_final = is_us | is_ext_us

        if is_res_gap.any():
            res_cls_blk = np.zeros((bh, ncol), dtype=np.uint8)
            for lr in range(bh):
                r_runs = res_runs_by_row[r0 + lr]
                if r_runs is not None:
                    for cs, ce, cls_code in r_runs:
                        res_cls_blk[lr, cs:ce] = cls_code

            gap_ca = is_res_gap & (res_cls_blk == RUN_RES_CA)
            if gap_ca.any():
                is_ca[gap_ca] = True
                res_ca_count += int(gap_ca.sum())

            gap_mx = is_res_gap & (res_cls_blk == RUN_RES_MX)
            if gap_mx.any():
                is_mx[gap_mx] = True
                res_mx_count += int(gap_mx.sum())

            gap_gl = is_res_gap & (res_cls_blk == RUN_RES_GL)
            if gap_gl.any():
                is_gl[gap_gl] = True
                res_gl_count += int(gap_gl.sum())

            gap_tie = is_res_gap & (res_cls_blk == RUN_RES_CA_MX)
            if gap_tie.any():
                rr, cc = np.nonzero(gap_tie)
                xs = gt[0] + (cc + 0.5) * gt[1]
                ys = gt[3] + (r0 + rr + 0.5) * gt[5]
                pts = np.column_stack((xs, ys))
                transformed = np.asarray(ct_to_4326.TransformPoints(pts))
                lats = transformed[:, 1]
                ca_tie = lats >= 40.0
                is_ca[rr[ca_tie], cc[ca_tie]] = True
                is_mx[rr[~ca_tie], cc[~ca_tie]] = True
                res_ca_count += int(ca_tie.sum())
                res_mx_count += int((~ca_tie).sum())

            gap_iso = is_res_gap & (res_cls_blk == 0)
            if gap_iso.any():
                rr, cc = np.nonzero(gap_iso)
                if nearest_grid is not None:
                    c_rows = np.minimum((r0 + rr) // ds_fac, nearest_grid.shape[0] - 1)
                    c_cols = np.minimum(cc // ds_fac, nearest_grid.shape[1] - 1)
                    assigned = nearest_grid[c_rows, c_cols]
                    m_gl = assigned == 20
                    m_oc = assigned == 21
                    m_ca = assigned == 22
                    m_mx = assigned == 23
                    if not (m_gl | m_oc | m_ca | m_mx).all():
                        raise RuntimeError("Isolated residual gap pixel assigned invalid EDT class")
                    if m_gl.any():
                        is_gl[rr[m_gl], cc[m_gl]] = True
                        res_gl_count += int(m_gl.sum())
                    if m_oc.any():
                        is_oc[rr[m_oc], cc[m_oc]] = True
                        res_ocean_count += int(m_oc.sum())
                    if m_ca.any():
                        is_ca[rr[m_ca], cc[m_ca]] = True
                        res_ca_count += int(m_ca.sum())
                    if m_mx.any():
                        is_mx[rr[m_mx], cc[m_mx]] = True
                        res_mx_count += int(m_mx.sum())
                else:
                    xs = gt[0] + (cc + 0.5) * gt[1]
                    ys = gt[3] + (r0 + rr + 0.5) * gt[5]
                    pts = np.column_stack((xs, ys))
                    transformed = np.asarray(ct_to_4326.TransformPoints(pts))
                    lats = transformed[:, 1]
                    ca_gap = lats >= 40.0
                    is_ca[rr[ca_gap], cc[ca_gap]] = True
                    is_mx[rr[~ca_gap], cc[~ca_gap]] = True
                    res_ca_count += int(ca_gap.sum())
                    res_mx_count += int((~ca_gap).sum())

        # 4-bit physical encoding for interior US
        steep = (s_blk >= 31) & (s_blk <= 250)
        phys_blk = np.zeros((bh, ncol), dtype=np.uint8)
        us_code = (
            steep.astype(np.uint8)
            | ((n11_blk == 11).astype(np.uint8) << 1)
            | (((n11_blk == 90) | (n11_blk == 95)).astype(np.uint8) << 2)
            | ((n11_blk == 12).astype(np.uint8) << 3)
        )
        phys_blk[is_us_final] = us_code[is_us_final]
        phys_blk[is_gl] = 20
        phys_blk[is_oc] = 21
        phys_blk[is_ca] = 22
        phys_blk[is_mx] = 23

        # Finalize DEM slope codes (254 = ocean/GL, 255 = foreign_ca/mx)
        slope_final = s_blk.copy()
        slope_final[is_gl | is_oc] = 254
        slope_final[is_ca | is_mx] = 255

        b01_blk = encode_buildable_class(n01_blk, phys_blk, s_blk, pk_blk)
        b11_blk = encode_buildable_class(n11_blk, phys_blk, s_blk, pk_blk)

        for cr in check_rows_30m:
            if r0 <= cr < r0 + bh:
                lr_c = cr - r0
                exp_sums_slope[cr] = int(slope_final[lr_c].sum(dtype=np.int64))
                exp_sums_phys[cr] = int(phys_blk[lr_c].sum(dtype=np.int64))
                exp_sums_b01[cr] = int(b01_blk[lr_c].sum(dtype=np.int64))
                exp_sums_b11[cr] = int(b11_blk[lr_c].sum(dtype=np.int64))

        ds_out_slope.GetRasterBand(1).WriteArray(slope_final, 0, r0)
        ds_out_phys.GetRasterBand(1).WriteArray(phys_blk, 0, r0)
        ds_out_b01.GetRasterBand(1).WriteArray(b01_blk, 0, r0)
        ds_out_b11.GetRasterBand(1).WriteArray(b11_blk, 0, r0)

    close_dataset(ds_out_slope, tmp_slope)
    close_dataset(ds_out_phys, tmp_phys)
    close_dataset(ds_out_b01, tmp_b01)
    close_dataset(ds_out_b11, tmp_b11)
    ds_out_slope = ds_out_phys = ds_out_b01 = ds_out_b11 = None

    for ds_in, lbl in (
        (ds_s, slope_raw_path), (ds_n11, nlcd11_filled_path), (ds_n01, nlcd01_filled_path),
        (ds_us, us_path), (ds_ca, ca_path), (ds_mx, mx_path), (ds_gl, gl_path), (ds_pk, park_path),
    ):
        close_dataset(ds_in, lbl, flush=False)
    ds_in = None
    ds_s = ds_n11 = ds_n01 = ds_us = ds_ca = ds_mx = ds_gl = ds_pk = None

    # Convert to 512x512 ZSTD COGs in out_dir, verify, and eagerly remove intermediate BigTIFFs
    out_slope = os.path.join(out_dir, "master_dem_slope.tif")
    out_phys = os.path.join(out_dir, "master_lu_phys.tif")
    out_b01 = os.path.join(out_dir, "master_buildable_2001.tif")
    out_b11 = os.path.join(out_dir, "master_buildable_2011.tif")

    min_nz_30m = 106496 if nrow > 106496 else None
    slope_valid = list(range(0, 251)) + [254, 255]
    phys_valid = list(range(0, 16)) + [20, 21, 22, 23]
    build_valid = list(range(0, 7))

    for tmp_p, out_p, exp_s, v_codes, lbl in (
        (tmp_slope, out_slope, exp_sums_slope, slope_valid, "master_dem_slope"),
        (tmp_phys, out_phys, exp_sums_phys, phys_valid, "master_lu_phys"),
        (tmp_b01, out_b01, exp_sums_b01, build_valid, "master_buildable_2001"),
        (tmp_b11, out_b11, exp_sums_b11, build_valid, "master_buildable_2011"),
    ):
        translate_to_cog(tmp_p, out_p, is_float=False)
        verify_u8_cog_stripes(out_p, nrow, ncol, exp_s, v_codes, min_nonzero_row=min_nz_30m, label=lbl)
        remove_if_exists(tmp_p)

    return {
        "master_dem_slope": out_slope,
        "master_lu_phys": out_phys,
        "master_buildable_2001": out_b01,
        "master_buildable_2011": out_b11,
        "marine_flood_count": marine_count,
        "residual_ca_count": res_ca_count,
        "residual_mx_count": res_mx_count,
        "residual_gl_count": res_gl_count,
        "residual_ocean_count": res_ocean_count,
    }


def build_coarse_grids(phys_30m_path, b01_30m_path, b11_30m_path, out_dir, work_dir, ncol, nrow, gt, srs_wkt):
    """
    Exact block-averaged Float32 ZSTD COGs:
      - 150m (5x5 px) & 300m (10x10 px) for master_lu_phys (10 bands)
      - 150m (5x5 px) for master_buildable_2001 & 2011 (7 bands each)
    """
    if (ncol % 10 != 0) or (nrow % 10 != 0):
        raise ValueError(f"Grid dimensions ({nrow}, {ncol}) must be divisible by 10 for 150m/300m aggregation.")

    ncol_150, nrow_150 = ncol // 5, nrow // 5
    ncol_300, nrow_300 = ncol // 10, nrow // 10
    gt_150 = (gt[0], gt[1] * 5.0, 0.0, gt[3], 0.0, gt[5] * 5.0)
    gt_300 = (gt[0], gt[1] * 10.0, 0.0, gt[3], 0.0, gt[5] * 10.0)

    tmp_p150 = os.path.join(work_dir, "tmp_lu_phys_150m.tif")
    tmp_p300 = os.path.join(work_dir, "tmp_lu_phys_300m.tif")
    tmp_b01_150 = os.path.join(work_dir, "tmp_buildable_2001_150m.tif")
    tmp_b11_150 = os.path.join(work_dir, "tmp_buildable_2011_150m.tif")

    ds_p150 = create_tiled_tif(tmp_p150, ncol_150, nrow_150, 10, gdal.GDT_Float32, gt_150, srs_wkt, predictor=3)
    ds_p300 = create_tiled_tif(tmp_p300, ncol_300, nrow_300, 10, gdal.GDT_Float32, gt_300, srs_wkt, predictor=3)
    ds_b01_150 = create_tiled_tif(tmp_b01_150, ncol_150, nrow_150, 7, gdal.GDT_Float32, gt_150, srs_wkt, predictor=3)
    ds_b11_150 = create_tiled_tif(tmp_b11_150, ncol_150, nrow_150, 7, gdal.GDT_Float32, gt_150, srs_wkt, predictor=3)

    for b_idx, nm in enumerate(LU_BAND_NAMES, start=1):
        ds_p150.GetRasterBand(b_idx).SetDescription(nm)
        ds_p300.GetRasterBand(b_idx).SetDescription(nm)
    for b_idx, nm in enumerate(BUILDABLE_BAND_NAMES, start=1):
        ds_b01_150.GetRasterBand(b_idx).SetDescription(nm)
        ds_b11_150.GetRasterBand(b_idx).SetDescription(nm)

    ds_in_p = gdal.Open(phys_30m_path, gdal.GA_ReadOnly)
    ds_in_b01 = gdal.Open(b01_30m_path, gdal.GA_ReadOnly)
    ds_in_b11 = gdal.Open(b11_30m_path, gdal.GA_ReadOnly)

    # Chunk height divisible by 10
    block_h = 500
    for r0 in range(0, nrow, block_h):
        bh = min(block_h, nrow - r0)
        bh_150 = bh // 5
        bh_300 = bh // 10
        r0_150 = r0 // 5
        r0_300 = r0 // 10

        p_blk = ds_in_p.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
        is_us = p_blk <= 15

        lu_indicators = [
            is_us & ((p_blk & 1) != 0),
            p_blk == 21,
            p_blk == 20,
            is_us & ((p_blk & 2) != 0),
            is_us & ((p_blk & 4) != 0),
            is_us & ((p_blk & 8) != 0),
            (is_us & (p_blk >= 1)) | (p_blk == 20) | (p_blk == 21),
            p_blk == 22,
            p_blk == 23,
            p_blk <= 21,
        ]
        for b_idx, ind in enumerate(lu_indicators, start=1):
            f_arr = ind.astype(np.float32)
            m150 = f_arr.reshape(bh_150, 5, ncol_150, 5).mean(axis=(1, 3))
            m300 = m150.reshape(bh_300, 2, ncol_300, 2).mean(axis=(1, 3))
            ds_p150.GetRasterBand(b_idx).WriteArray(m150, 0, r0_150)
            ds_p300.GetRasterBand(b_idx).WriteArray(m300, 0, r0_300)

        for ds_src, ds_dst in ((ds_in_b01, ds_b01_150), (ds_in_b11, ds_b11_150)):
            b_blk = ds_src.GetRasterBand(1).ReadAsArray(0, r0, ncol, bh)
            for code_k in range(7):
                m150 = (b_blk == code_k).astype(np.float32).reshape(bh_150, 5, ncol_150, 5).mean(axis=(1, 3))
                ds_dst.GetRasterBand(code_k + 1).WriteArray(m150, 0, r0_150)
        ds_src = ds_dst = None

    close_dataset(ds_p150, tmp_p150)
    close_dataset(ds_p300, tmp_p300)
    close_dataset(ds_b01_150, tmp_b01_150)
    close_dataset(ds_b11_150, tmp_b11_150)
    ds_p150 = ds_p300 = ds_b01_150 = ds_b11_150 = None

    close_dataset(ds_in_p, phys_30m_path, flush=False)
    close_dataset(ds_in_b01, b01_30m_path, flush=False)
    close_dataset(ds_in_b11, b11_30m_path, flush=False)
    ds_in_p = ds_in_b01 = ds_in_b11 = None

    out_p150 = os.path.join(out_dir, "master_lu_phys_150m.tif")
    out_p300 = os.path.join(out_dir, "master_lu_phys_300m.tif")
    out_b01_150 = os.path.join(out_dir, "master_buildable_2001_150m.tif")
    out_b11_150 = os.path.join(out_dir, "master_buildable_2011_150m.tif")

    lu_part = {8, 9, 10}
    build_part = {1, 2, 3, 4, 5, 6, 7}

    for tmp_p, out_p, r_out, c_out, p_bands, is_150, lbl in (
        (tmp_p150, out_p150, nrow_150, ncol_150, lu_part, True, "master_lu_phys_150m"),
        (tmp_p300, out_p300, nrow_300, ncol_300, lu_part, False, "master_lu_phys_300m"),
        (tmp_b01_150, out_b01_150, nrow_150, ncol_150, build_part, True, "master_buildable_2001_150m"),
        (tmp_b11_150, out_b11_150, nrow_150, ncol_150, build_part, True, "master_buildable_2011_150m"),
    ):
        translate_to_cog(tmp_p, out_p, is_float=True)
        verify_float_cog_stripes(out_p, r_out, c_out, p_bands, is_150m=is_150, label=lbl)
        remove_if_exists(tmp_p)

    return {
        "master_lu_phys_150m": out_p150,
        "master_lu_phys_300m": out_p300,
        "master_buildable_2001_150m": out_b01_150,
        "master_buildable_2011_150m": out_b11_150,
    }


def build_step_a_slope_vrt(slope11_files, out_dir):
    """
    Average non-NA pixels (s1 + s2)/2 on duplicate tile pairs in native longlat,
    then assemble master_step_a_slope11.vrt strictly in native longlat.
    """
    groups = {}
    for fp in slope11_files:
        ds = gdal.Open(fp, gdal.GA_ReadOnly)
        if ds is None:
            raise RuntimeError(f"Cannot open slope11 file: {fp}")
        gt = ds.GetGeoTransform()
        nx = ds.RasterXSize
        ny = ds.RasterYSize
        xmin = round(gt[0], 6)
        ymax = round(gt[3], 6)
        xmax = round(gt[0] + nx * gt[1], 6)
        ymin = round(gt[3] + ny * gt[5], 6)
        close_dataset(ds, fp, flush=False)
        ds = None
        key = (xmin, ymin, xmax, ymax, nx, ny)
        groups.setdefault(key, []).append(fp)

    vrt_inputs = []
    dedup_dir = os.path.join(out_dir, "step_a_slope11_dedup")
    dedup_pairs = 0

    for key, files in groups.items():
        if len(files) == 1:
            vrt_inputs.append(files[0])
            continue

        dedup_pairs += 1
        os.makedirs(dedup_dir, exist_ok=True)
        out_fp = os.path.join(dedup_dir, f"dedup_{dedup_pairs:04d}.tif")

        ds0 = gdal.Open(files[0], gdal.GA_ReadOnly)
        nx, ny = ds0.RasterXSize, ds0.RasterYSize
        gt = ds0.GetGeoTransform()
        proj = ds0.GetProjection()
        nodata0 = ds0.GetRasterBand(1).GetNoDataValue()
        close_dataset(ds0, files[0], flush=False)
        ds0 = None

        acc = np.zeros((ny, nx), dtype=np.float64)
        cnt = np.zeros((ny, nx), dtype=np.int32)
        for fp in files:
            ds_f = gdal.Open(fp, gdal.GA_ReadOnly)
            b = ds_f.GetRasterBand(1)
            nd = b.GetNoDataValue()
            arr = b.ReadAsArray().astype(np.float64)
            close_dataset(ds_f, fp, flush=False)
            ds_f = None
            valid = ~np.isnan(arr)
            if nd is not None and not math.isnan(nd):
                valid &= (arr != nd)
            acc[valid] += arr[valid]
            cnt[valid] += 1

        nd_out = float(nodata0) if nodata0 is not None else -9999.0
        out_arr = np.full((ny, nx), nd_out, dtype=np.float64)
        nz = cnt > 0
        out_arr[nz] = acc[nz] / cnt[nz]

        drv = gdal.GetDriverByName("GTiff")
        ds_out = drv.Create(
            out_fp, nx, ny, 1, gdal.GDT_Float64,
            options=["TILED=YES", "COMPRESS=ZSTD", "PREDICTOR=3"]
        )
        ds_out.SetGeoTransform(gt)
        ds_out.SetProjection(proj)
        b_out = ds_out.GetRasterBand(1)
        b_out.SetNoDataValue(nd_out)
        b_out.WriteArray(out_arr)
        close_dataset(ds_out, out_fp)
        ds_out = None
        vrt_inputs.append(out_fp)

    vrt_path = os.path.join(out_dir, "master_step_a_slope11.vrt")
    ds_vrt = gdal.BuildVRT(vrt_path, vrt_inputs)
    close_dataset(ds_vrt, vrt_path)
    ds_vrt = None

    with open(vrt_path, "r", encoding="utf-8") as f:
        vrt_xml = f.read()
    n_sources = vrt_xml.count("<ComplexSource>") + vrt_xml.count("<SimpleSource>")
    if n_sources != len(vrt_inputs):
        raise RuntimeError(
            f"Step-A slope VRT dropped sources: expected {len(vrt_inputs)}, got {n_sources} in {vrt_path}"
        )
    ds_chk = gdal.Open(vrt_path, gdal.GA_ReadOnly)
    if ds_chk is None or ds_chk.RasterXSize <= 0 or ds_chk.RasterYSize <= 0:
        raise RuntimeError(f"Step-A slope VRT failed readability check: {vrt_path}")
    close_dataset(ds_chk, vrt_path, flush=False)
    ds_chk = None

    return vrt_path, dedup_pairs


def main():
    args = parse_args()
    with open(args.config, "r", encoding="utf-8") as f:
        cfg = json.load(f)

    out_dir = cfg["out_dir"]
    work_dir = cfg["work_dir"]
    os.makedirs(out_dir, exist_ok=True)
    os.makedirs(work_dir, exist_ok=True)

    xmin, xmax, ymin, ymax = [float(v) for v in cfg["grid_extent"]]
    res = float(cfg["grid_res"])
    ncol = int(round((xmax - xmin) / res))
    nrow = int(round((ymax - ymin) / res))
    gt = (xmin, res, 0.0, ymax, 0.0, -res)

    srs = osr.SpatialReference()
    srs.ImportFromEPSG(5070)
    srs_wkt = srs.ExportToWkt()

    # Rasterize masks onto master grid
    us_path = os.path.join(work_dir, "mask_us_state.tif")
    ca_path = os.path.join(work_dir, "mask_ca_land.tif")
    mx_path = os.path.join(work_dir, "mask_mx_land.tif")
    gl_path = os.path.join(work_dir, "mask_gl_water.tif")
    pk_path = os.path.join(work_dir, "mask_nps_parks.tif")

    rasterize_gpkg_mask(cfg["us_states_gpkg"], us_path, ncol, nrow, gt, srs_wkt)
    rasterize_gpkg_mask(cfg["ca_mask_gpkg"], ca_path, ncol, nrow, gt, srs_wkt)
    rasterize_gpkg_mask(cfg["mx_mask_gpkg"], mx_path, ncol, nrow, gt, srs_wkt)
    rasterize_gpkg_mask(cfg["gl_water_gpkg"], gl_path, ncol, nrow, gt, srs_wkt)
    rasterize_gpkg_mask(cfg["nps_parks_gpkg"], pk_path, ncol, nrow, gt, srs_wkt)

    # Step 1: DEM slope
    slope_raw_path, dem_void_count, dem_void_locs = build_dem_slope(cfg, ncol, nrow, gt, srs_wkt)

    # Step 2: NLCD 2011 & 2001 clean alignment + pre-fill QA
    nlcd11_clean = os.path.join(work_dir, "nlcd_2011_clean.tif")
    nlcd01_clean = os.path.join(work_dir, "nlcd_2001_clean.tif")
    nlcd11_pre_counts = build_clean_nlcd(cfg["nlcd_2011_files"], nlcd11_clean, us_path, cfg, ncol, nrow, gt, srs_wkt)
    nlcd01_pre_counts = build_clean_nlcd(cfg["nlcd_2001_files"], nlcd01_clean, us_path, cfg, ncol, nrow, gt, srs_wkt)

    # Step 3a: Streaming 2-pass RLE flood fill + 3-flag boundary topology + coarse EDT
    flood_res = run_streaming_rle_flood_fill(us_path, ca_path, mx_path, gl_path, nrow, ncol, res=res)

    # Step 3b: Halo-padded tiled EDT interior fill
    nlcd11_filled = os.path.join(work_dir, "nlcd_2011_filled.tif")
    nlcd01_filled = os.path.join(work_dir, "nlcd_2001_filled.tif")
    fill11_count = fill_interior_nlcd_edt(nlcd11_clean, us_path, nlcd11_filled, nrow, ncol, gt, srs_wkt)
    fill01_count = fill_interior_nlcd_edt(nlcd01_clean, us_path, nlcd01_filled, nrow, ncol, gt, srs_wkt)
    remove_if_exists(nlcd11_clean)
    remove_if_exists(nlcd01_clean)

    # Step 3c & 4: Build 4-bit physical COG, 7-state buildable COGs, final DEM slope COG
    master_res = build_master_products(
        cfg, ncol, nrow, gt, srs_wkt, slope_raw_path,
        nlcd11_filled, nlcd01_filled,
        us_path, ca_path, mx_path, gl_path, pk_path,
        flood_res,
    )
    del flood_res
    remove_if_exists(slope_raw_path)
    remove_if_exists(nlcd11_filled)
    remove_if_exists(nlcd01_filled)

    # Step 5: Optional Step-A native longlat slope VRT
    step_a_vrt = None
    dedup_pairs = 0
    if cfg.get("build_step_a_slope") and cfg.get("slope11_files"):
        step_a_vrt, dedup_pairs = build_step_a_slope_vrt(cfg["slope11_files"], out_dir)

    # Step 6: 150m and 300m Float32 ZSTD COGs
    coarse_res = build_coarse_grids(
        master_res["master_lu_phys"], master_res["master_buildable_2001"],
        master_res["master_buildable_2011"],
        out_dir, work_dir, ncol, nrow, gt, srs_wkt,
    )

    qa_payload = {
        "paths": {
            "master_dem_slope": master_res["master_dem_slope"],
            "master_lu_phys": master_res["master_lu_phys"],
            "master_lu_phys_150m": coarse_res["master_lu_phys_150m"],
            "master_lu_phys_300m": coarse_res["master_lu_phys_300m"],
            "master_buildable_2001": master_res["master_buildable_2001"],
            "master_buildable_2011": master_res["master_buildable_2011"],
            "master_buildable_2001_150m": coarse_res["master_buildable_2001_150m"],
            "master_buildable_2011_150m": coarse_res["master_buildable_2011_150m"],
            "master_step_a_slope11": step_a_vrt,
        },
        "qa": {
            "dem_void_count": dem_void_count,
            "dem_void_locations": dem_void_locs,
            "nlcd_2011_pre_fill_counts": nlcd11_pre_counts,
            "nlcd_2001_pre_fill_counts": nlcd01_pre_counts,
            "interior_fill_2011_count": fill11_count,
            "interior_fill_2001_count": fill01_count,
            "marine_flood_count": master_res["marine_flood_count"],
            "residual_ca_count": master_res["residual_ca_count"],
            "residual_mx_count": master_res["residual_mx_count"],
            "residual_gl_count": master_res["residual_gl_count"],
            "residual_ocean_count": master_res["residual_ocean_count"],
            "step_a_dedup_pairs": dedup_pairs,
        },
    }

    with open(cfg["qa_json"], "w", encoding="utf-8") as f:
        json.dump(qa_payload, f, indent=2)

    # Also write flat CSV summaries for dependency-free R ingestion
    with open(os.path.join(work_dir, "qa_paths.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["key", "path"])
        for k, v in qa_payload["paths"].items():
            w.writerow([k, "" if v is None else v])

    with open(os.path.join(work_dir, "qa_scalars.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["metric", "value"])
        for k in (
            "dem_void_count", "interior_fill_2011_count", "interior_fill_2001_count",
            "marine_flood_count", "residual_ca_count", "residual_mx_count",
            "residual_gl_count", "residual_ocean_count", "step_a_dedup_pairs"
        ):
            w.writerow([k, qa_payload["qa"][k]])

    with open(os.path.join(work_dir, "qa_void_locs.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["row", "col", "x", "y"])
        for loc in dem_void_locs:
            w.writerow([loc["row"], loc["col"], loc["x"], loc["y"]])

    for tag, counts_dict in (("2011", nlcd11_pre_counts), ("2001", nlcd01_pre_counts)):
        with open(os.path.join(work_dir, f"qa_nlcd_{tag}_counts.csv"), "w", newline="", encoding="utf-8") as f:
            w = csv.writer(f)
            w.writerow(["code", "count"])
            for code_k, cnt_v in sorted(counts_dict.items(), key=lambda kv: int(kv[0])):
                w.writerow([code_k, cnt_v])


if __name__ == "__main__":
    main()
