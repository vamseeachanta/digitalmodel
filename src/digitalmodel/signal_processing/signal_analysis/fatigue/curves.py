"""
S-N curve implementations for fatigue analysis

Provides various S-N curve models and material databases.
"""

import numbers

import numpy as np
import pandas as pd
from typing import Dict, Optional, Union, Tuple
import logging

from digitalmodel.fatigue import c203_sn_tables as _c203
from digitalmodel.fatigue.sn_library import get_library_curve, require_confirmed_curve

logger = logging.getLogger(__name__)
_bs_c = get_library_curve("BS7608:C:air")
_BS_C_PARAMS = {
    "curve_id": _bs_c.curve_id, "standard_edition": _bs_c.standard_edition,
    "A": 10**_bs_c.log_a1, "m": _bs_c.m1,
    "A1": 10**_bs_c.log_a1, "m1": _bs_c.m1,
    "A2": 10**_bs_c.log_a2, "m2": _bs_c.m2,
    "N_transition": _bs_c.n_transition, "fatigue_limit": _bs_c.endurance_limit,
    "a2_mode": "tabulated", "cutoff": False,
}


def _bs_catalogue_params(curve_id: str) -> Dict:
    """Bilinear parameters of a BS 7608 catalogue record (tabulated A2)."""
    rec = get_library_curve(curve_id)
    return {
        "curve_id": rec.curve_id, "standard_edition": rec.standard_edition,
        "A": 10**rec.log_a1, "m": rec.m1, "A1": 10**rec.log_a1, "m1": rec.m1,
        "A2": 10**rec.log_a2, "m2": rec.m2,
        "N_transition": rec.n_transition, "fatigue_limit": rec.endurance_limit,
        "a2_mode": "tabulated", "cutoff": False,
    }


def _api_catalogue_params(curve_id: str) -> Dict:
    """Bilinear parameters of an API RP 2A catalogue record (tabulated A2).

    The record states no fatigue limit, so the second segment runs down to
    zero stress (``cutoff`` False).
    """
    rec = get_library_curve(curve_id)
    return {
        "curve_id": rec.curve_id, "standard_edition": rec.standard_edition,
        "source": rec.source,
        "A": 10**rec.log_a1, "m": rec.m1, "A1": 10**rec.log_a1, "m1": rec.m1,
        "A2": 10**rec.log_a2, "m2": rec.m2,
        "N_transition": rec.n_transition, "fatigue_limit": 0.0,
        "a2_mode": "tabulated", "cutoff": False,
    }


#: Catalogue records whose lives signal_analysis takes from the record itself,
#: so that the segment switch at the knee is the library's (#6281).
_DELEGATED_RECORDS = {"API-RP-2A:WJ:air": get_library_curve("API-RP-2A:WJ:air")}


def _record_cycles(record, S: np.ndarray) -> np.ndarray:
    """Lives from a catalogue record, with NaN life for a NaN stress (#6282).

    The library refuses NaN (ValueError, #6489), so NaN entries are replaced
    by a placeholder stress before the call and set to NaN afterwards.
    """
    S = np.asarray(S, dtype=float)
    nan = np.isnan(S)
    N = np.array(record.cycles(np.where(nan, 1.0, S)), dtype=float,
                 ndmin=1).reshape(S.shape)
    N[nan] = np.nan
    return N


def _matches_record(params: Dict, record) -> bool:
    """True when the curve parameters are still those of ``record``."""
    expected = {"A": 10**record.log_a1, "m": record.m1, "A2": 10**record.log_a2,
                "m2": record.m2, "N_transition": record.n_transition}
    try:
        return all(np.isclose(float(params.get(k, np.nan)), v, rtol=1e-12, atol=0)
                   for k, v in expected.items())
    except (TypeError, ValueError):
        return False


def resolve_bilinear_parameters(params: Dict, expected: Optional[Dict] = None) -> Dict:
    """Bind a Class C catalogue reference to its published parameters."""
    if params.get("curve_id") != _bs_c.curve_id:
        return params
    expected = _BS_C_PARAMS if expected is None else expected
    for key, value in expected.items():
        if key not in params:
            continue
        supplied = params[key]
        if isinstance(value, (float, int)) and not isinstance(value, bool):
            try:
                matches = np.isclose(float(supplied), value, rtol=1e-12, atol=0)
            except (TypeError, ValueError, OverflowError):
                matches = False
        else:
            matches = supplied == value
        if not matches:
            raise ValueError(f"Conflicting parameter {key!r} for {_bs_c.curve_id}")
    return {**params, **expected}


class SNCurve:
    """
    S-N curve model for fatigue analysis
    
    Supports various curve types and standards (DNV, API, BS, etc.)
    """

    # Standard DNV curves (DNV-RP-C203), in air, from
    # digitalmodel.fatigue.c203_sn_tables, verified against DNV-RP-C203 (2011)
    # Table 2-1 (#2165): A = 10^log a1, m = m1 above the knee at 1e7 cycles,
    # A2 = 10^log a2 (tabulated), m2 = 5 below it. No cut-off: DNV-RP-C203
    # (2011) section 2.4 has none for variable-amplitude loading; the tabulated
    # fatigue limit at 1e7 cycles is kept for reporting only. A1/m1 repeat
    # A/m so that FatigueDamageCalculator reads the same curve from
    # get_curve_parameters().
    DNV_CURVES = {
        name: {
            "A": 10.0**p.log_a1_air,
            "m": p.m1,
            "A1": 10.0**p.log_a1_air,
            "m1": p.m1,
            "A2": 10.0**p.log_a2,
            "m2": p.m2,
            "fatigue_limit": p.fatigue_limit_mpa,
            "N_transition": _c203.N_KNEE_AIR,
            "cutoff": False,
            "a2_mode": "tabulated",
        }
        for name, p in _c203.BILINEAR.items()
    }

    # API RP 2A-WSD curves from the shared catalogue (#6281). WJ is
    # 'API-RP-2A:WJ:air', 21st edition with Supplements 1 to 3, clause 5.5.1,
    # Table 5.5.1-1: log a = 12.48, m = 3 to 1e7 cycles, then log a = 16.13,
    # m = 5, no fatigue limit. The former single-slope WJ (A = 4.24e11,
    # m = 3.17) and the X and X' rows had no cited source. X and X' are not
    # confirmed against a held edition in the catalogue (#4265), so they
    # refuse to run (UnconfirmedSNCurveError); see API_REFUSED.
    API_CURVES = {
        "WJ": _api_catalogue_params("API-RP-2A:WJ:air"),
    }
    API_REFUSED = {"X": "API-RP-2A:X:air", "X_prime": "API-RP-2A:X':air"}

    # BS 7608:2014 (+A1:2015) clause 16.2, Table 18 design curves in air, both
    # segments (clause 16.4 slope m + 2 below the knee, no cut-off), from the
    # shared catalogue with the edition in each entry (#5434, PRO-118). The
    # former rows matched the wrong StandardSNCurves rows: class B used m = 3
    # for the m = 4 of Table 18 (life 1.56x long at 400 MPa). W is class W1.
    BS_CURVES = {
        "C": _BS_C_PARAMS.copy(),
        **{
            name: _bs_catalogue_params(f"BS7608:{cls}:air")
            for name, cls in (("B", "B"), ("D", "D"), ("E", "E"), ("F", "F"),
                              ("F2", "F2"), ("G", "G"), ("W", "W1"))
        },
    }

    def __init__(self, curve_type: str = 'power_law', **params):
        """
        Initialize S-N curve

        Parameters
        ----------
        curve_type : str
            Type of curve: 'power_law', 'bilinear', 'basquin', 'standard'
        **params
            Curve parameters or standard curve name

        Notes
        -----
        Bilinear curves take ``A``, ``m``, ``m2``, ``N_transition`` and
        optionally ``fatigue_limit``, ``cutoff`` and ``A2``. How the second
        intercept is chosen is set by ``a2_mode``:

        * ``"continuity"`` (default): the second intercept is derived so that
          the two segments meet at ``N_transition``,
          ``A2 = N_transition * S_transition**m2``; a supplied ``A2`` is
          ignored. This is the behaviour of every user-built curve before
          #2165.
        * ``"tabulated"`` (opt-in): the supplied ``A2`` is used as given, so
          the curve follows a published table; it need not be continuous at
          the knee. ``A2`` is then required. The DNV-RP-C203 standard curves
          set this mode.

        The same rule applies to the inverse, :meth:`get_stress_range`.
        """
        self.curve_type = curve_type
        self.params = params

        # Load standard curve if specified
        if curve_type == 'standard':
            self._load_standard_curve()
        self._resolve_class_c_parameters()

    def _resolve_class_c_parameters(self):
        """Keep named Class C coefficients consistent at every consumer."""
        if self.params.get("curve_id") != _bs_c.curve_id:
            return
        if self.curve_type != "bilinear":
            raise ValueError("BS7608:C:air requires a bilinear curve")
        self.params = resolve_bilinear_parameters(self.params, self.BS_CURVES["C"])

    def _load_standard_curve(self):
        """Load parameters for standard curve"""
        standard = self.params.get('standard', 'DNV')
        curve_class = self.params.get('class', 'D')

        if standard.upper() == 'DNV':
            if curve_class in self.DNV_CURVES:
                self.params.update(self.DNV_CURVES[curve_class])
                self.curve_type = 'bilinear'  # DNV curves are bilinear
            else:
                raise ValueError(f"Unknown DNV curve class: {curve_class}")

        elif standard.upper() == 'API':
            if curve_class in self.API_REFUSED:
                require_confirmed_curve(self.API_REFUSED[curve_class])
                raise ValueError(f"API curve class {curve_class} is not confirmed")
            if curve_class in self.API_CURVES:
                self.params.update(self.API_CURVES[curve_class])
                self.curve_type = 'bilinear'
            else:
                raise ValueError(f"Unknown API curve class: {curve_class}")

        elif standard.upper() == 'BS':
            if curve_class in self.BS_CURVES:
                self.params.update(self.BS_CURVES[curve_class])
                self.curve_type = 'bilinear'
            else:
                raise ValueError(f"Unknown BS curve class: {curve_class}")
        else:
            raise ValueError(f"Unknown standard: {standard}")

        logger.info(f"Loaded {standard} {curve_class} curve")

    def get_allowable_cycles(self, stress_range: Union[float, np.ndarray]) -> Union[float, np.ndarray]:
        """
        Calculate allowable cycles for given stress range
        
        Parameters
        ----------
        stress_range : float or array-like
            Stress range(s) in MPa: Python or NumPy int/float, scalar or
            array of any shape, including an object-dtype array or pandas
            Series whose elements are all such numbers (Python ints beyond
            int64 too). NaN gives NaN life; zero, negative and -inf give
            infinite life; +inf gives zero life.

        Returns
        -------
        float or array
            Allowable number of cycles

        Raises
        ------
        TypeError
            For None, booleans, text, dates, times or any other non-real
            dtype (as in the S-N library, #6489 and #6626).
        OverflowError
            For a Python int beyond float range.
        """
        self._resolve_class_c_parameters()
        # Real numbers only, as in the S-N library (#6489): dates, times,
        # booleans, text and None are refused, not read as MPa. Then float,
        # so that an integer stress can hold the infinite life below the
        # fatigue limit and take negative powers (#6282).
        raw = np.asarray(stress_range)
        # An object array or Series of real numbers (mixed int/float, Python
        # ints beyond int64) is converted first, as in the S-N library (#6626);
        # bool and np.timedelta64 pass numbers.Real but are not MPa.
        if raw.dtype.kind == "O" and all(
            isinstance(x, numbers.Real)
            and not isinstance(x, (bool, np.bool_, np.timedelta64))
            for x in raw.flat
        ):
            try:
                raw = raw.astype(float)
            except OverflowError:
                raise OverflowError(
                    "stress_range is too large to convert to float"
                ) from None
        if raw.dtype.kind not in "iuf":
            raise TypeError(
                f"stress_range must be real numbers in MPa, got "
                f"{type(stress_range).__name__} (dtype {raw.dtype})"
            )
        stress_range = raw.astype(float)

        if self.curve_type == 'power_law':
            N = self._power_law(stress_range)
        elif self.curve_type == 'bilinear':
            N = self._bilinear(stress_range)
        elif self.curve_type == 'basquin':
            N = self._basquin(stress_range)
        else:
            raise ValueError(f"Unknown curve type: {self.curve_type}")

        return N

    def _power_law(self, S: np.ndarray) -> np.ndarray:
        """
        Power law S-N curve: N = A * S^(-m)
        
        Parameters
        ----------
        S : np.ndarray
            Stress range
            
        Returns
        -------
        np.ndarray
            Allowable cycles
        """
        A = self.params.get('A', 1e12)
        m = self.params.get('m', 3.0)
        fatigue_limit = self.params.get('fatigue_limit', 0)

        S = np.asarray(S, dtype=float)
        N = np.full_like(S, np.nan)  # NaN stress gives NaN life

        # Above fatigue limit
        above_limit = S > fatigue_limit
        N[above_limit] = A * (S[above_limit] ** (-m))

        # At or below fatigue limit - infinite life
        N[S <= fatigue_limit] = np.inf

        return N

    def _bilinear(self, S: np.ndarray) -> np.ndarray:
        """
        Bilinear S-N curve (two slopes)
        
        Parameters
        ----------
        S : np.ndarray
            Stress range
            
        Returns
        -------
        np.ndarray
            Allowable cycles
        """
        if self.params.get('curve_id') == _bs_c.curve_id:
            self._resolve_class_c_parameters()
            return _record_cycles(_bs_c, S)
        record = _DELEGATED_RECORDS.get(self.params.get('curve_id'))
        if record is not None and _matches_record(self.params, record):
            return _record_cycles(record, S)

        A = self.params.get('A', 1e12)
        m = self.params.get('m', 3.0)
        fatigue_limit = self.params.get('fatigue_limit', 0)
        N_transition = self.params.get('N_transition', 1e7)

        # Second slope parameters (for high cycle fatigue)
        m2 = self.params.get('m2', 5.0)

        # Calculate transition stress
        S_transition = (A / N_transition) ** (1 / m)

        S = np.asarray(S, dtype=float)
        N = np.full_like(S, np.nan)  # NaN stress gives NaN life

        # High stress regime (low cycle)
        high_stress = S > S_transition
        N[high_stress] = A * (S[high_stress] ** (-m))

        # A curve without a cut-off (DNV-RP-C203) continues on the second
        # segment all the way down; otherwise the fatigue limit applies.
        cutoff = self.params.get("cutoff", True)
        if not cutoff:
            fatigue_limit = 0.0

        # Medium stress regime (high cycle)
        medium_stress = (S <= S_transition) & (S > fatigue_limit)
        A2, m2 = self._second_segment(A, m, m2, N_transition, S_transition)
        N[medium_stress] = A2 * (S[medium_stress] ** (-m2))

        # Below fatigue limit
        N[S <= fatigue_limit] = np.inf

        return N

    def _second_segment(
        self, A: float, m: float, m2: float, N_transition: float, S_transition: float
    ) -> Tuple[float, float]:
        """Intercept and slope of the bilinear second segment per ``a2_mode``.

        ``"continuity"`` (default) derives the intercept for continuity at the
        knee and ignores a supplied ``A2``; ``"tabulated"`` uses the supplied
        ``A2`` (required).
        """
        mode = self.params.get("a2_mode", "continuity")
        if mode == "tabulated":
            if "A2" not in self.params:
                raise ValueError("a2_mode='tabulated' needs A2")
            return self.params["A2"], m2
        if mode != "continuity":
            raise ValueError(
                f"Unknown a2_mode: {mode!r} (use 'continuity' or 'tabulated')"
            )
        if m2 != m:
            # Calculate A2 to ensure continuity
            return N_transition * (S_transition**m2), m2
        return A, m

    def _basquin(self, S: np.ndarray) -> np.ndarray:
        """
        Basquin's equation: S_a = sigma_f * (2N)^b, with S_a = S / 2

        Basquin's law is written in the alternating stress (amplitude),
        half the stress range (Dowling, Mechanical Behavior of Materials,
        4th ed., 2013, Sec. 9.7), so N = 0.5 * (S / (2 sigma_f))^(1/b) (#6143).

        Parameters
        ----------
        S : np.ndarray
            Stress range

        Returns
        -------
        np.ndarray
            Allowable cycles
        """
        sigma_f = self.params.get('sigma_f', 1000)  # Fatigue strength coefficient
        b = self.params.get('b', -0.1)  # Fatigue strength exponent

        N = 0.5 * ((0.5 * S / sigma_f) ** (1 / b))

        return N

    def get_stress_range(self, n_cycles: Union[float, np.ndarray]) -> Union[float, np.ndarray]:
        """
        Calculate stress range for given number of cycles (inverse S-N)
        
        Parameters
        ----------
        n_cycles : float or array-like
            Number of cycles
            
        Returns
        -------
        float or array
            Stress range in MPa
        """
        self._resolve_class_c_parameters()
        n_cycles = np.asarray(n_cycles, dtype=float)

        if self.curve_type == 'power_law':
            A = self.params.get('A', 1e12)
            m = self.params.get('m', 3.0)
            S = (A / n_cycles) ** (1 / m)

        elif self.curve_type == 'bilinear':
            A = self.params.get('A', 1e12)
            m = self.params.get('m', 3.0)
            N_transition = self.params.get('N_transition', 1e7)
            m2 = self.params.get('m2', 5.0)

            S_transition = (A / N_transition) ** (1 / m)

            S = np.full_like(n_cycles, np.nan, dtype=float)

            # Low cycle regime
            low_cycle = n_cycles <= N_transition
            S[low_cycle] = (A / n_cycles[low_cycle]) ** (1 / m)

            # High cycle regime
            high_cycle = n_cycles > N_transition
            A2, m2 = self._second_segment(A, m, m2, N_transition, S_transition)
            S[high_cycle] = (A2 / n_cycles[high_cycle]) ** (1 / m2)

        elif self.curve_type == 'basquin':
            sigma_f = self.params.get('sigma_f', 1000)
            b = self.params.get('b', -0.1)
            # sigma_f * (2N)^b is the amplitude; the range is twice it (#6143).
            S = 2.0 * sigma_f * (2 * n_cycles) ** b

        else:
            raise ValueError(f"Unknown curve type: {self.curve_type}")

        return S

    def plot_curve(self, n_min: float = 1e3, n_max: float = 1e8,
                  stress_unit: str = 'MPa') -> Tuple[np.ndarray, np.ndarray]:
        """
        Generate data for plotting S-N curve
        
        Parameters
        ----------
        n_min : float
            Minimum number of cycles
        n_max : float
            Maximum number of cycles
        stress_unit : str
            Stress unit for display
            
        Returns
        -------
        n_cycles : np.ndarray
            Cycle array
        stress_range : np.ndarray
            Stress range array
        """
        n_cycles = np.logspace(np.log10(n_min), np.log10(n_max), 100)
        stress_range = self.get_stress_range(n_cycles)

        # Remove infinite life points for plotting
        finite_mask = np.isfinite(stress_range)
        n_cycles = n_cycles[finite_mask]
        stress_range = stress_range[finite_mask]

        return n_cycles, stress_range

    def get_curve_parameters(self) -> Dict:
        """
        Get curve parameters dictionary
        
        Returns
        -------
        dict
            Curve parameters
        """
        params = dict(self.params)
        if self.curve_type == 'bilinear':
            # Write the defaults _bilinear uses, so that a reader of the
            # exported dict (FatigueDamageCalculator) evaluates the same curve
            # and does not fall back to its legacy A1/m1 defaults. Catalogue
            # curves already carry every key, so setdefault leaves them as
            # they are; a curve_id naming no record (None, a user label)
            # must not suppress the defaults.
            for key, value in self._BILINEAR_DEFAULTS.items():
                params.setdefault(key, value)
        return {
            'type': self.curve_type,
            **params
        }

    # Defaults of _bilinear and _second_segment.
    _BILINEAR_DEFAULTS = {
        'A': 1e12, 'm': 3.0, 'N_transition': 1e7, 'm2': 5.0,
        'fatigue_limit': 0, 'a2_mode': 'continuity',
    }

    @classmethod
    def from_test_data(cls, test_data: pd.DataFrame, 
                       curve_type: str = 'power_law') -> 'SNCurve':
        """
        Fit S-N curve from test data
        
        Parameters
        ----------
        test_data : pd.DataFrame
            Test data with columns: stress_range, cycles_to_failure
        curve_type : str
            Type of curve to fit
            
        Returns
        -------
        SNCurve
            Fitted S-N curve
        """
        # Log-log linear regression for power law
        log_S = np.log10(test_data['stress_range'].values)
        log_N = np.log10(test_data['cycles_to_failure'].values)

        # Fit: log(N) = log(A) - m * log(S)
        coeffs = np.polyfit(log_S, log_N, 1)
        m = -coeffs[0]
        A = 10 ** coeffs[1]

        # Observed failures alone provide no evidence of an endurance limit.
        params = {"A": A, "m": m, "fatigue_limit": 0}
        if curve_type == "basquin":
            # S/2 = sigma_f (2N)^b, with N = A / S^m.
            params.update(b=-1 / m, sigma_f=(2 * A) ** (1 / m) / 2)

        logger.info(f"Fitted S-N curve: A={A:.2e}, m={m:.2f}")

        return cls(curve_type=curve_type, **params)
