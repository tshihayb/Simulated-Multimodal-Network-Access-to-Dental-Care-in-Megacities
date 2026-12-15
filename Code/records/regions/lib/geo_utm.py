# geo_utm.py: UTM zone 38N (EPSG:32638) forward and inverse projection (Kruger series), and small geometry helpers,
# for the record scripts that place points on the district map.
import math
import numpy as np, shapely
_a = 6378137.0; _f = 1 / 298.257223563; _k0 = 0.9996; _n = _f / (2 - _f)
_A = _a / (1 + _n) * (1 + _n**2 / 4 + _n**4 / 64)
_al = (_n / 2 - 2 * _n**2 / 3 + 5 * _n**3 / 16, 13 * _n**2 / 48 - 3 * _n**3 / 5, 61 * _n**3 / 240)
_be = (_n / 2 - 2 * _n**2 / 3 + 37 * _n**3 / 96, _n**2 / 48 + _n**3 / 15, 17 * _n**3 / 480)
_de = (2 * _n - 2 * _n**2 / 3 - 2 * _n**3, 7 * _n**2 / 3 - 8 * _n**3 / 5, 56 * _n**3 / 15)
_lon0 = math.radians(45.0)
def fwd(lon, lat):
    lon = np.radians(np.asarray(lon, float)); lat = np.radians(np.asarray(lat, float))
    t = np.sinh(np.arctanh(np.sin(lat)) - 2 * math.sqrt(_n) / (1 + _n) * np.arctanh(2 * math.sqrt(_n) / (1 + _n) * np.sin(lat)))
    xi = np.arctan2(t, np.cos(lon - _lon0)); eta = np.arctanh(np.sin(lon - _lon0) / np.sqrt(1 + t * t))
    E = eta + sum(a * np.cos(2 * j * xi) * np.sinh(2 * j * eta) for j, a in enumerate(_al, 1))
    N = xi + sum(a * np.sin(2 * j * xi) * np.cosh(2 * j * eta) for j, a in enumerate(_al, 1))
    return 500000 + _k0 * _A * E, _k0 * _A * N
def inv(E, N):
    xi = np.asarray(N, float) / (_k0 * _A); eta = (np.asarray(E, float) - 500000) / (_k0 * _A)
    xp = xi - sum(b * np.sin(2 * j * xi) * np.cosh(2 * j * eta) for j, b in enumerate(_be, 1))
    ep = eta - sum(b * np.cos(2 * j * xi) * np.sinh(2 * j * eta) for j, b in enumerate(_be, 1))
    chi = np.arcsin(np.sin(xp) / np.cosh(ep))
    lat = chi + sum(d * np.sin(2 * j * chi) for j, d in enumerate(_de, 1))
    lon = _lon0 + np.arctan2(np.sinh(ep), np.cos(xp))
    return np.degrees(lon), np.degrees(lat)
def to_utm(g): return shapely.transform(g, lambda c: np.column_stack(fwd(c[:, 0], c[:, 1])))
def to_ll(g): return shapely.transform(g, lambda c: np.column_stack(inv(c[:, 0], c[:, 1])))
def valid(g): return g if g.is_valid else shapely.make_valid(g)
def polys(g): return [p for p in shapely.get_parts(g) if p.geom_type == "Polygon"]
