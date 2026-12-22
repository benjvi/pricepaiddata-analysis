"""Small offline SVG paths in an equirectangular projection centred on Barcelona."""

import math
from collections import Counter, defaultdict


def reduce_line(points, threshold=0.55):
    if len(points) < 3:
        return points
    x, y = points[0]
    dx, dy = points[-1][0] - x, points[-1][1] - y
    length = max(dx * dx + dy * dy, 1e-12)

    def distance(point):
        a, b = point[0] - x, point[1] - y
        u = max(0, min(1, (a * dx + b * dy) / length))
        return math.hypot(a - u * dx, b - u * dy)

    i = max(range(1, len(points) - 1), key=lambda j: distance(points[j]))
    if distance(points[i]) < threshold:
        return [points[0], points[-1]]
    return reduce_line(points[: i + 1])[:-1] + reduce_line(points[i:])


def simplify(geo):
    def rings(item):
        geom = item["geometry"]
        polygons = geom["coordinates"]
        if geom["type"] == "Polygon":
            polygons = [polygons]
        return [ring for polygon in polygons for ring in polygon]

    features = geo["features"]
    points = [p for f in features for r in rings(f) for p in r]
    left = min(p[0] for p in points)
    top = max(p[1] for p in points)
    scale = 700 / (top - min(p[1] for p in points))

    def project(p):
        return (
            round((p[0] - left) * scale * math.cos(math.radians(41.4)), 1),
            round((top - p[1]) * scale, 1),
        )

    result = {}
    vertices = defaultdict(set)
    for f in features:
        props = f["properties"]
        path = ""
        for ring in rings(f):
            for x, y in ring:
                vertices[round(x, 6), round(y, 6)].add(int(props["BARRI"]))
            simplified = reduce_line([project(p) for p in ring])
            if len(simplified) >= 4:
                path += "M" + " ".join(f"{x:g},{y:g}" for x, y in simplified[:-1]) + "Z"
        if not path:
            raise ValueError(props["NOM"])
        result[int(props["BARRI"])] = {
            "name": props["NOM"],
            "district": int(props["DISTRICTE"]),
            "path": path,
        }
    if sorted(result) != list(range(1, 74)):
        raise ValueError("Check geometry coverage")
    for i, area in result.items():
        counts = Counter(
            j for ids in vertices.values() if i in ids for j in ids if i != j
        )
        area["adj"] = sorted(j for j, count in counts.items() if count >= 2)
    return dict(sorted(result.items()))
