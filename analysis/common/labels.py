import numpy as np

DISTANCES = (2, 9, 18, 30, 45, 62, 82)
ANGLES = np.deg2rad(np.arange(0, 360, 15))
RESTARTS, SWEEPS = 6, 40


def overlap(a, b):
    width = min(a[2], b[2]) - max(a[0], b[0])
    height = min(a[3], b[3]) - max(a[1], b[1])
    return width * height if width > 0 and height > 0 else 0.0


def segments_cross(a, b, c, d):
    def side(p, q, r):
        return (r[1] - p[1]) * (q[0] - p[0]) - (q[1] - p[1]) * (r[0] - p[0])

    return side(c, d, a) * side(c, d, b) < 0 and side(a, b, c) * side(a, b, d) < 0


def segment_hits(p, q, box):
    for t in np.linspace(0.08, 0.92, 12):
        x, y = p[0] + t * (q[0] - p[0]), p[1] + t * (q[1] - p[1])
        if box[0] <= x <= box[2] and box[1] <= y <= box[3]:
            return True
    return False


def box_distance(p, box):
    dx = max(box[0] - p[0], 0, p[0] - box[2])
    dy = max(box[1] - p[1], 0, p[1] - box[3])
    return np.hypot(dx, dy)


def candidates(point, size, area, radius):
    (x, y), (w, h) = point, size
    options = []
    for distance in DISTANCES:
        for angle in ANGLES:
            dx, dy = np.cos(angle), np.sin(angle)
            r = radius + distance
            cx = x if abs(dx) < 1e-6 else x + dx * r + w / 2 * np.sign(np.round(dx, 6))
            cy = y if abs(dy) < 1e-6 else y + dy * r + h / 2 * np.sign(np.round(dy, 6))
            box = (cx - w / 2, cy - h / 2, cx + w / 2, cy + h / 2)
            anchor = (min(max(x, box[0]), box[2]), min(max(y, box[1]), box[3]))
            length = np.hypot(anchor[0] - x, anchor[1] - y)
            inside = box[0] >= area[0] and box[2] <= area[2] and box[1] >= area[1] and box[3] <= area[3]
            cost = 0.6 * length + (0 if dx >= -0.01 else 3) + (0 if dy >= -0.01 else 1.5)
            options.append((box, anchor, cost if inside else cost + 1e6, length))
    return options


def place_labels(points, sizes, area, radius, crowded):
    n = len(points)
    options = [candidates(points[i], sizes[i], area, radius) for i in range(n)]
    markers = [(x - radius, y - radius, x + radius, y + radius) for x, y in points]
    far = radius + 4

    def cost(i, k, chosen):
        box, anchor, total, length = options[i][k]
        for j in range(n):
            total += 60 * overlap(box, markers[j])
            if j == i:
                continue
            other, other_anchor, _, other_length = options[j][chosen[j]]
            total += 40 * overlap(box, other)
            if length > far and other_length > far and segments_cross(points[i], anchor, points[j], other_anchor):
                total += 250
            if length > far and segment_hits(points[i], anchor, other):
                total += 200
            if other_length > far and segment_hits(points[j], other_anchor, box):
                total += 200
            if box_distance(points[j], box) < length + 3:
                total += 120
        return total + (60 if crowded[i] and length < radius + 8 else 0)

    rng = np.random.default_rng(0)
    best, best_cost = None, np.inf
    for _ in range(RESTARTS):
        chosen = [int(np.argmin([o[2] for o in options[i]])) for i in range(n)]
        for _ in range(SWEEPS):
            changed = False
            for i in rng.permutation(n):
                k = int(np.argmin([cost(i, q, chosen) for q in range(len(options[i]))]))
                if k != chosen[i]:
                    chosen[i], changed = k, True
            if not changed:
                break
        total = sum(cost(i, chosen[i], chosen) for i in range(n))
        if total < best_cost:
            best, best_cost = list(chosen), total
    return [options[i][best[i]] for i in range(n)]
