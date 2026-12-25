class Polynomial():
    """Polynomial equation solver using numerical and symbolic methods."""

    def solve_by_coefficients(self, coefficients):
        """Solve a polynomial equation using its coefficients.

        Uses numpy.roots to find the roots of a polynomial defined by
        its coefficients.

        Args:
            coefficients: List of polynomial coefficients, highest power first.

        Returns:
            numpy.ndarray: Array of roots of the polynomial.
        """
        import numpy as np

        # coefficients = [3.2, 2, 1]
        solution = np.roots(coefficients)
        return solution

    def solve_using_sympy(self):
        """Solve a polynomial equation using SymPy symbolic computation.

        Demonstrates solving x^2 - 2 = 0 using symbolic algebra.
        """
        from sympy import solve, symbols

        x = symbols("x")
        solution = solve(x**2 - 2, x)
        print(solution)

        print(solution[0])
        print(float(solution[0]))


class Scipy_Interpolation():
    """Interpolation solver using scikit-learn KNeighborsRegressor."""

    def solve_y_for_X(self, X, y, n_neighbors, input_array_to_predict):
        """Predict y values for given input using K-nearest neighbors regression.

        Args:
            X: Training feature data (array-like of shape [n_samples, n_features]).
            y: Training target values (array-like of shape [n_samples]).
            n_neighbors: Number of neighbors to use for prediction. Must be
                an integer (Python or NumPy); a float, bool or string is
                refused rather than truncated.
            input_array_to_predict: Feature array to predict a value for.

        Returns:
            numpy.ndarray: Predicted values for the input array.

        Raises:
            TypeError: If n_neighbors is not an integer.
        """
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
        neigh.fit(X, y)
        return neigh.predict([input_array_to_predict])


class FFT_Methods():
    """Fast Fourier Transform analysis methods."""

    def numpy_fft(self):
        """Demonstrate FFT computation and plotting using NumPy and SciPy.

        Generates a composite sine wave signal and plots its frequency
        spectrum using FFT.
        """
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
    """Geometric computation utilities for spatial data analysis."""

    def max_distance_for_spatial_sets(self, spatial_data_sets):
        """Compute maximum and minimum pairwise distances in spatial data.

        Args:
            spatial_data_sets: Array of spatial coordinates with shape
                [n_points, n_dimensions].

        Returns:
            dict: Dictionary with 'distance_max', 'distance_min',
                'max_data_set', and 'min_data_set' keys. The minimum is the
                smallest distance over all pairs of points.

        Raises:
            ValueError: If there are fewer than two points, the points have
                no coordinates, or a coordinate is not finite.
        """
        import numpy as np
        from scipy.spatial.distance import pdist, squareform

        points = np.asarray(spatial_data_sets, dtype=float)
        if points.ndim != 2 or points.shape[0] < 2:
            raise ValueError("spatial_data_sets needs at least two points as rows")
        if points.shape[1] == 0:
            raise ValueError("spatial_data_sets points need at least one coordinate")
        if not np.all(np.isfinite(points)):
            raise ValueError("spatial_data_sets must hold finite coordinates only")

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
