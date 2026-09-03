"""Defaults and UI constants for Quadrant Folding background subtraction."""

from __future__ import annotations

from typing import List, Dict, Any

# Spinbox Ranges
RMIN_RMAX_RANGE = (-1, 5000)
EQUATOR_HEIGHT_RANGE = (1, 1000)
EQUATOR_CENTER_RANGE = (1, 1000)
LAYER_LINE_RANGE = (1, 1000)
N_PEAKS_RANGE = (0, 20)
PEAK_WIDTH_RANGE = (1, 200)
BG_PARAM_RANGE = (1, 1000)
TOPHAT_RANGE = (1, 200)
RADIAL_BIN_RANGE = (1, 200)
ITERATIONS_RANGE = (1, 1000)
PIXEL_RANGE_LIMIT = (0, 100)  # percent

# Default Values
DEFAULT_RMIN_RMAX = -1
DEFAULT_EQUATOR_HEIGHT = 100
DEFAULT_EQUATOR_CENTER = 70
DEFAULT_LAYER_SPACING = 80
DEFAULT_LAYER_WIDTH = 8
# Equatorial Bragg-peak mask (BackgroundFittingDialog Mask section)
DEFAULT_N_PEAKS = 4
DEFAULT_PEAK_WIDTH = 30
DEFAULT_GAUSSIAN_FWHM = 15
DEFAULT_BOXCAR_SIZE = 15
DEFAULT_CYCLES = 250
DEFAULT_WINDOW_SIZE = 15
DEFAULT_WINDOW_SEP = 10
DEFAULT_PIXEL_MIN = 0
DEFAULT_PIXEL_MAX = 25
DEFAULT_THETA_BIN_INDEX = 4
DEFAULT_DEGREE_INDEX = 1
DEFAULT_RADIAL_BIN = 10
DEFAULT_SMOOTHING = 0.1
DEFAULT_TENSION = 1.0
DEFAULT_TOPHAT_SIZE = 50
DEFAULT_MAX_ITERATIONS = 20
DEFAULT_EARLY_STOP = 0.005
# Transition-mode merge radius/delta (GUI spinbox defaults, see
# BackgroundSubtractionDialog.tranRSpnBx / tranDeltaSpnBx)
DEFAULT_TRANSITION_RADIUS = 400
DEFAULT_TRANSITION_DELTA = 60
DEFAULT_OPTIMIZE_TIMEOUT = 20  # minutes; 0 = disabled
OPTIMIZE_TIMEOUT_RANGE = (0, 300)  # minutes
DEFAULT_OPTIMIZE_TIMEOUT_SINGLE_RUN = 2 * 60  # 2 minutes
POLARIZATION_CORRECTION_OPTIONS = ["Unpolarized", "Horizontal", "Vertical"]
DEFAULT_POLARIZATION_CORRECTION_MODE = "Unpolarized"
DEFAULT_MEAN_MSE = 0.0142451
DEFAULT_MEAN_NEG_SYN = 0.513271
DEFAULT_MEAN_BASELINE = 0.344556
DEFAULT_MEAN_NEG_CON = 0.188804
SYNTHETIC_AMPLITUDE_FRAC_I0 = 0.05
SYNTHETIC_AMPLITUDE_FRAC_I1 = 0.02
DEFAULT_MEAN_SMOOTH = 0.00148682
MIN_EVAL_BASELINE = 0.05
DEFAULT_EVAL_BASELINE = MIN_EVAL_BASELINE
DEFAULT_AMP = 500.0
# Legacy flags key "sigma_x_div" / "sigma_y_div" defaults (not the same as Gaussian σ in the UI)
DEFAULT_SIGMA_X = 0.0
DEFAULT_SIGMA_Y = 0.0
# Synthetic Gaussian parameters (UI + QuadrantFolder clamping)
MIN_SYNTHETIC_AMPLITUDE = 500.0
MIN_SYNTHETIC_SIGMA_X = 2.0
MIN_SYNTHETIC_SIGMA_Y = 2.0
DEFAULT_SYNTHETIC_SIGMA_X = 10.0
DEFAULT_SYNTHETIC_SIGMA_Y = 6.0
DEFAULT_SYNTHETIC_AMPLITUDE = 5000.0
# Divisors used to auto-derive synthetic Gaussian sigmas from the equator (i0)
# and first-layer-line (m1) positions when no explicit sigma is supplied. See
# QuadrantFolder._ensure_synthetic_gaussian_params. Overridable via the
# "sigma_x_div" / "sigma_y_div" processing flags.
DEFAULT_SIGMA_X_DIV = 5.0
DEFAULT_SIGMA_Y_DIV = 10.0

DEFAULT_WEIGHT_MSE = 0.01
DEFAULT_WEIGHT_NEG_SYN = 0.05
DEFAULT_WEIGHT_BASELINE = 0.8
DEFAULT_WEIGHT_NEG_CON = 0.05
DEFAULT_WEIGHT_SMOOTH = 0.1


# Iterative 2D Background Fitting (BackgroundFittingDialog)
# Second general-background component options and default selection.
COMP2_OPTIONS = ["auto", "lorentzian", "powerlaw", "stretched"]
DEFAULT_COMP2_INDEX = 1  # "lorentzian"
# Downsample factor used during fitting (speed).
FIT_DOWNSAMPLE_RANGE = (1, 8)
DEFAULT_FIT_DOWNSAMPLE = 2
# Number of equator<->general alternating rounds.
FIT_MAX_ITERATIONS_RANGE = (1, 10)
DEFAULT_FIT_MAX_ITERATIONS = 5
# Maximum least-squares iterations (function evaluations) for the fits.
FIT_MAX_NFEV_RANGE = (50, 100000)
FIT_MAX_NFEV_STEP = 100
DEFAULT_EQUATOR_MAX_NFEV = 1000
DEFAULT_GENERAL_MAX_NFEV = 600
# Reduction spinbox defaults (percent) and auto-reduce toggle.
FIT_REDUCTION_RANGE = (0.0, 100.0)  # percent
DEFAULT_GENERAL_REDUCTION = 5.0
DEFAULT_EQUATOR_REDUCTION = 5.0
DEFAULT_AUTO_REDUCE = True


# Downsample and Frequency Options
DOWNSAMPLE_OPTIONS = ["1", "2", "4"]
DEFAULT_DOWNSAMPLE_INDEX = 1
THETA_BIN_OPTIONS = ["3", "5", "10", "15", "30", "45", "90"]
DEGREE_OPTIONS = ["0.5", "1", "2", "3", "5", "9", "10", "15"]
FREQ_OPTIONS = ["sparse", "medium", "dense"]
DEFAULT_FREQ = "medium"

# BG Subtraction Methods
BG_METHODS = [
    "None",
    "Average",
    "2D Convexhull",
    "Circularly-symmetric",
    "White-top-hats",
    "Smoothed-Gaussian",
    "Smoothed-BoxCar",
    "Roving Window",
]
OPTIMIZATION_METHODS = BG_METHODS[:]  # Include all methods for optimization
DEFAULT_OPTIMIZATION_METHODS = ["White-top-hats", "Smoothed-Gaussian"]
DEFAULT_OPTIMIZATION_STEPS = "100, 50, 25, 10, 5, 3, 1, 0.1"


def parse_optimization_steps(raw: str | None = None) -> List[float]:
    """Parse optimization step sizes into a list of numbers."""
    steps_text = (raw or DEFAULT_OPTIMIZATION_STEPS).replace(";", ",").strip()
    if not steps_text:
        return []

    steps: List[float] = []
    for part in steps_text.split(","):
        val = part.strip()
        if not val:
            continue
        try:
            num = float(val)
        except ValueError:
            continue
        if num > 0:
            if abs(num - int(num)) < 1e-9:
                steps.append(int(num))
            else:
                steps.append(num)
    return steps


def build_default_flags() -> Dict[str, Any]:
    """Return default processing flags derived from the dialog defaults."""
    default_degree = float(DEGREE_OPTIONS[DEFAULT_DEGREE_INDEX])
    default_downsample = int(DOWNSAMPLE_OPTIONS[DEFAULT_DOWNSAMPLE_INDEX])

    # Notes on intentionally-omitted keys:
    #   - bin_theta / bin_theta_out: still exposed in the UI (thetabinCB /
    #     thetaBinOutCB combos) for compatibility, but QuadrantFolder.process()
    #     does not consume them anywhere; do NOT include them here.
    #   - amp: orphaned old name. QuadrantFolder reads synthetic_amplitude
    #     instead (see QuadrantFolder.evaluateResult and _ensure_synthetic_*).
    # sigma_x_div / sigma_y_div override the divisors QuadrantFolder uses to
    # auto-derive synthetic sigmas from i0 / m1 (see _ensure_synthetic_*).
    flags: Dict[str, Any] = {
        "bgsub": "None",
        "cirmin": DEFAULT_PIXEL_MIN,
        "cirmax": DEFAULT_PIXEL_MAX,
        "win_size_x": DEFAULT_WINDOW_SIZE,
        "win_size_y": DEFAULT_WINDOW_SIZE,
        "win_sep_x": DEFAULT_WINDOW_SEP,
        "win_sep_y": DEFAULT_WINDOW_SEP,
        "radial_bin": DEFAULT_RADIAL_BIN,
        "smooth": DEFAULT_SMOOTHING,
        "tension": DEFAULT_TENSION,
        "tophat": DEFAULT_TOPHAT_SIZE,
        "fwhm": DEFAULT_GAUSSIAN_FWHM,
        "boxcar_x": DEFAULT_BOXCAR_SIZE,
        "boxcar_y": DEFAULT_BOXCAR_SIZE,
        "cycles": DEFAULT_CYCLES,
        "degree": default_degree,
        "downsample": default_downsample,
        "smooth_image": False,
        "apply_solid_angle_correction": False,
        "apply_polarization_correction": False,
        "polarization_correction_mode": DEFAULT_POLARIZATION_CORRECTION_MODE,
        "optimize": False,
        "optimize_each_image": False,
        "save_metrics_to_csv": False,
        # When False, processing still writes the CSV outputs but skips
        # writing the per-image .tif files (folded result + bg.tif).
        # Defaults to True so existing runs keep emitting tif patterns.
        "save_patterns": True,
        "methods": list(DEFAULT_OPTIMIZATION_METHODS),
        "steps": parse_optimization_steps(DEFAULT_OPTIMIZATION_STEPS),
        "early_stop": DEFAULT_EARLY_STOP,
        "max_iterations": DEFAULT_MAX_ITERATIONS,
        "optimize_timeout": DEFAULT_OPTIMIZE_TIMEOUT,
        # Transition-mode (bg_options==1) radius/delta. Mirror the GUI
        # spinbox defaults so headless emits the same flags the GUI does
        # even when qfsettings.json omits them; only consumed in
        # transition mode, so harmless for other bg_options.
        "transition_radius": DEFAULT_TRANSITION_RADIUS,
        "transition_delta": DEFAULT_TRANSITION_DELTA,
        "bgsub_out": "None",
        "cirmin_out": DEFAULT_PIXEL_MIN,
        "cirmax_out": DEFAULT_PIXEL_MAX,
        "win_size_x_out": DEFAULT_WINDOW_SIZE,
        "win_size_y_out": DEFAULT_WINDOW_SIZE,
        "win_sep_x_out": DEFAULT_WINDOW_SEP,
        "win_sep_y_out": DEFAULT_WINDOW_SEP,
        "radial_bin_out": DEFAULT_RADIAL_BIN,
        "smooth_out": DEFAULT_SMOOTHING,
        "tension_out": DEFAULT_TENSION,
        "tophat_out": DEFAULT_TOPHAT_SIZE,
        "fwhm_out": DEFAULT_GAUSSIAN_FWHM,
        "boxcar_x_out": DEFAULT_BOXCAR_SIZE,
        "boxcar_y_out": DEFAULT_BOXCAR_SIZE,
        "cycles_out": DEFAULT_CYCLES,
        "mean_metric_values": {
            "MSE_SYN_MEAN": float(DEFAULT_MEAN_MSE),
            "SHARE_NEG_SYN_MEAN": float(DEFAULT_MEAN_NEG_SYN),
            "SHARE_NON_BASELINE_MEAN": float(DEFAULT_MEAN_BASELINE),
            "SHARE_NEG_CON_MEAN": float(DEFAULT_MEAN_NEG_CON),
            "SMOOTH_MEAN": float(DEFAULT_MEAN_SMOOTH),
        },
        "persist_evaluation_baseline": False,
        "evaluation_baseline": float(DEFAULT_EVAL_BASELINE),
        "persist_synthetic_data": False,
        "freq": DEFAULT_FREQ,
        "metric_weights": {
            "MSE": float(DEFAULT_WEIGHT_MSE),
            "Share_Neg_Synthetic": float(DEFAULT_WEIGHT_NEG_SYN),
            "Share_Non_Baseline": float(DEFAULT_WEIGHT_BASELINE),
            "Share_Neg_Connected": float(DEFAULT_WEIGHT_NEG_CON),
            "Smoothness": float(DEFAULT_WEIGHT_SMOOTH),
        },
        "equator_mask_height": DEFAULT_EQUATOR_HEIGHT,
        "equator_center_beam_width": DEFAULT_EQUATOR_CENTER,
        "m1": DEFAULT_LAYER_SPACING,
        "layer_line_width": DEFAULT_LAYER_WIDTH,
        "sigma_x_div": DEFAULT_SIGMA_X_DIV,
        "sigma_y_div": DEFAULT_SIGMA_Y_DIV,
    }

    return flags
