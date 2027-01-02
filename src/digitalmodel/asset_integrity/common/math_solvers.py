"""Mathematical solver utilities for asset integrity analyses."""

from digitalmodel.common import validate


class Polynomial():

    def solve_by_coefficients(self, coefficients):
        '''
        Author: Vamsee Achanta
        Date Updated: 2018-17-07
        Objective: To solve a polynomial equation using coefficients
        '''
        import numpy as np

        # Keep complex polynomials, but check real data before NumPy can
        # discard missing leading/trailing coefficients as zeros.
        if np.iscomplexobj(coefficients):
            if (np.ndim(coefficients) != 1 or np.ma.is_masked(coefficients)
                    or any(np.ma.is_masked(c) or np.asarray(c).dtype.kind == "b"
                           for c in coefficients)
                    or not np.isfinite(coefficients).all()):
                raise ValueError("coefficients must be finite numbers")
        else:
            coefficients = validate.finite_values("coefficients", coefficients)
        if not np.any(coefficients):
            raise ValueError("coefficients must include a nonzero term")
        return np.roots(coefficients)

    def solve_using_sympy(self):
        '''
        Author: Vamsee Achanta
        Date Updated: 2018-17-07
        Objective: To solve a polynomial equation using symbolic language
        '''
        from sympy import solve, symbols

        x = symbols("x")
        solution = solve(x**2 - 2, x)
        print(solution)

        print(solution[0])
        print(float(solution[0]))


class Scipy_Interpolation():

    def solve_y_for_X(self, X, y, n_neighbors, input_array_to_predict):
        import operator

        import numpy as np

        # sklearn accepts only an integral count; int() would truncate 1.9 to 1
        if isinstance(n_neighbors, (bool, np.bool_)):
            raise TypeError("n_neighbors must be an integer, got a bool")
        try:
            n_neighbors = operator.index(n_neighbors)
        except TypeError:
            raise TypeError(
                f"n_neighbors must be an integer, got {n_neighbors!r}"
            ) from None

        from sklearn.neighbors import KNeighborsRegressor
        neigh = KNeighborsRegressor(n_neighbors=n_neighbors)
        neigh.fit(validate.finite_values("X", X), validate.finite_values("y", y))
        point = validate.finite_values("input_array_to_predict", input_array_to_predict)
        return neigh.predict([point])


class FFT_Methods():

    def numpy_fft(self):
        import matplotlib.pyplot as plt
        import numpy as np
        import scipy.fftpack

        # https://stackoverflow.com/questions/25735153/plotting-a-fast-fourier-transform-in-python
        # Number of samplepoints
        N = 600
        # sample spacing
        T = 1.0 / 800.0
        x = np.linspace(0.0, N * T, N)
        y = np.sin(50.0 * 2.0 * np.pi * x) + 0.5 * np.sin(80.0 * 2.0 * np.pi * x)
        yf = scipy.fftpack.fft(y)
        xf = np.linspace(0.0, 1.0 / (2.0 * T), N / 2)

        fig, ax = plt.subplots()
        ax.plot(xf, 2.0 / N * np.abs(yf[:N // 2]))
        plt.show()


class Geometry():

    def max_distance_for_spatial_sets(self, spatial_data_sets):
        import numpy as np
        from scipy.spatial.distance import pdist, squareform

        points = validate.finite_values("spatial_data_sets", spatial_data_sets)
        if points.ndim != 2 or points.shape[0] < 2:
            raise ValueError("spatial_data_sets needs at least two points as rows")
        if points.shape[1] == 0:
            raise ValueError("spatial_data_sets points need at least one coordinate")

        # issue #6320: the minimum is over all pairs, not only point 0's pairs
        pair_distances = pdist(points)
        D = squareform(pair_distances)
        distance_max = pair_distances.max()
        distance_min = pair_distances.min()
        # a point's distance to itself is not a pair (matters when all coincide)
        off_diagonal = ~np.eye(len(points), dtype=bool)
        max_data_set = np.where((D == distance_max) & off_diagonal)
        min_data_set = np.where((D == distance_min) & off_diagonal)
        result = {
            'distance_max': distance_max,
            'distance_min': distance_min,
            'max_data_set': max_data_set[0],
            'min_data_set': min_data_set[0]
        }

        return result
