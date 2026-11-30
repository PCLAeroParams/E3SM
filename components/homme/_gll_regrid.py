"""Cached barycentric interpolation from unstructured (lon, lat) columns
onto a fixed target grid.

Precomputes the Delaunay triangulation of the source points ONCE and
resolves the barycentric weights for every target point ONCE, so the
per-value cost of an interpolation is a single einsum instead of a
full triangulation + point-location.  Big win when the same source
grid feeds many level / time / variable slices (nlev=64 * 13 days * 2
vars = 1664 slices for the DCMIP cross-section plot).

Periodic lon padding across the dateline is handled here so downstream
plot scripts stay simple.
"""

import numpy as np
from scipy.spatial import Delaunay


class GllRegridder:
    """Reusable barycentric regridder from (lon_src, lat_src) columns
    onto a rectangular (LON, LAT) target mesh.

    Usage:
        R = GllRegridder(lon_src_deg, lat_src_deg, LON, LAT)
        Z = R.interp(values)      # values shape (ncol,)  -> (nlat, nlon)
        Zs = R.interp_many(V)     # V shape (n, ncol)     -> (n, nlat, nlon)
    """

    def __init__(self, lon_src, lat_src, LON, LAT, lon_pad_band=20.0):
        # Periodic lon padding: replicate near-dateline points on the
        # opposite side so the triangulation covers [0, 360] with no seam.
        dup_w = lon_src < lon_pad_band
        dup_e = lon_src > (360.0 - lon_pad_band)
        lon_all = np.concatenate([lon_src,
                                  lon_src[dup_w] + 360.0,
                                  lon_src[dup_e] - 360.0])
        lat_all = np.concatenate([lat_src, lat_src[dup_w], lat_src[dup_e]])
        self._idx_map = np.concatenate([np.arange(len(lon_src)),
                                        np.nonzero(dup_w)[0],
                                        np.nonzero(dup_e)[0]])
        pts_src = np.column_stack([lon_all, lat_all])

        self._tri = Delaunay(pts_src, qhull_options='QJ')

        tgt = np.column_stack([LON.ravel(), LAT.ravel()])
        simplex = self._tri.find_simplex(tgt)
        self._out_shape = LON.shape
        self._valid = simplex >= 0
        # Barycentric weights for every valid target point
        s_valid = simplex[self._valid]
        transform = self._tri.transform[s_valid]                # (M, 3, 2)
        delta = tgt[self._valid] - transform[:, 2]
        b = np.einsum('ijk,ik->ij', transform[:, :2], delta)
        self._weights = np.column_stack([b, 1.0 - b.sum(axis=1)])  # (M, 3)
        self._vertices = self._tri.simplices[s_valid]              # (M, 3)

    def interp(self, values):
        """values shape (ncol,) -> (nlat, nlon) with NaN outside hull."""
        v_all = values[self._idx_map]
        out = np.full(self._out_shape, np.nan)
        z = np.einsum('ij,ij->i', v_all[self._vertices], self._weights)
        out.reshape(-1)[self._valid] = z
        return out

    def interp_many(self, values_stack):
        """values_stack shape (n, ncol) -> (n, nlat, nlon)."""
        n = values_stack.shape[0]
        out = np.empty((n,) + self._out_shape)
        for i in range(n):
            out[i] = self.interp(values_stack[i])
        return out
