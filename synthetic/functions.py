import numpy as np


def w_shaped(x):
    return np.where(x < 0, np.abs(x + 0.5), np.abs(x - 0.5))


def random_sign(x):
    return np.random.choice([-1, 1], size=len(x))


def local_dependence(x):
    y = np.random.normal(0, 0.1, size=len(x))
    inside = (x > 0.4) & (x < 0.6)
    y[inside] = x[inside]
    return y


def sigmoid(x):
    return np.select([x <= 0.49, x <= 0.51], [0.0, 50 * (x - 0.5) + 0.5], 1.0)


def spike(x):
    return np.select([x < 0.05, x < 0.1], [20 * x, -18 * x + 1.9], -x / 9 + 1 / 9)


def bimodal(x):
    return np.where(np.random.choice([0, 1], size=len(x)) == 1, x, 1 - x)


FUNCTIONS = {
    "linear": (lambda x: x, -1, 1),
    "parabolic": (lambda x: 4 * x**2, -1, 1),
    "cubic": (lambda x: 128 * (x - 1 / 3) ** 3 - 48 * (x - 1 / 3) ** 2 - 12 * (x - 1 / 3) + 2, -1.5, 2.5),
    "exponential": (lambda x: 10 ** (3 * x) - 1, -0.25, 1.25),
    "linear_periodic": (lambda x: np.sin(10 * np.pi * x) + x, -1, 1),
    "sinusoidal_fourier": (lambda x: np.sin(16 * np.pi * x), -1, 1),
    "sinusoidal_non_fourier": (lambda x: np.sin(13 * np.pi * x), -1, 1),
    "sinusoidal_varying": (lambda x: np.sin(7 * np.pi * x * (1 + x)), -1, 1),
    "random": (lambda x: np.random.random(len(x)), -1, 1),
    "w_shaped": (w_shaped, -1, 1),
    "circular": (lambda x: random_sign(x) * np.sqrt(1 - x**2), -1, 1),
    "logarithmic": (lambda x: np.log(x + 1e-5), 0, 1),
    "step": (lambda x: (x > 0.5).astype(float), -0.5, 1.5),
    "piecewise": (lambda x: np.where(x < 0.5, x, 1 - x), -10, 10),
    "heteroscedastic": (lambda x: x + np.random.normal(0, np.abs(x)), -10, 10),
    "x_shape": (lambda x: random_sign(x) * x, -1, 1),
    "diamond": (lambda x: random_sign(x) * (1 - np.abs(x)), -1, 1),
    "two_parabolas": (lambda x: random_sign(x) * x**2, -1, 1),
    "local_dependence": (local_dependence, -1, 1),
    "radial": (lambda x: np.exp(-((x - 0.5) ** 2) / 0.02), -1, 1),
    "logistic_map": (lambda x: 3.9 * x * (1 - x), -1, 1),
    "sigmoid": (sigmoid, 0, 1),
    "spike": (spike, 0, 1),
    "spiral": (lambda x: 4 * np.pi * x * np.sin(4 * np.pi * x), -10, 10),
    "bimodal": (bimodal, -10, 10),
    "sawtooth": (lambda x: x - np.floor(x), -10, 10),
}
LABELS = {name: name.replace("_", " ").capitalize() for name in FUNCTIONS} | {
    "linear_periodic": "Linear-periodic",
    "sinusoidal_fourier": "Sinusoidal (Fourier frequency)",
    "sinusoidal_non_fourier": "Sinusoidal (non-Fourier frequency)",
    "sinusoidal_varying": "Sinusoidal (varying frequency)",
    "w_shaped": "W-shaped",
    "x_shape": "X shape",
}
NOISE = (0.3, 0.65, 1.0, 1.65)
