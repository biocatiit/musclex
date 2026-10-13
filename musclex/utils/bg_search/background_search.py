import os
import json
import traceback
import cv2
import numpy as np
from scipy.signal import find_peaks, peak_widths
from scipy import ndimage
from scipy.ndimage.filters import gaussian_filter, convolve1d

from .background_search_utils import *
from ...converted_fortran.converted_fortran import *
from ...utils import qf_defaults

try:
    from ...utils.histogram_processor import *
    from ...utils.image_processor import *
except:  # for coverage
    from utils.histogram_processor import *
    from utils.image_processor import *


# =============== Utils for Masking ===============


def get_projection(
    img, gap, orientation=0, avg=False, half=False, offset=0, center=None
):
    """
    :param orientation: 1 for meridian, 0 for equator
    """
    if center is None:
        center = img.shape[0] // 2, img.shape[1] // 2

    if orientation == 0:
        arr = img[center[0] + offset - gap // 2 : center[0] + offset + gap // 2, :]
    else:
        arr = img[:, center[1] + offset - gap // 2 : center[1] + offset + gap // 2]

    if avg:
        projection = np.mean(arr, axis=orientation)
    else:
        projection = np.sum(arr, axis=orientation)
    if half:
        projection = projection[len(projection) // 2 :]
    return projection


def find_m1_peak(meridian_half, rmin=10):
    """Estimate the M1 layer-line spacing from meridian peaks.

    Finds the prominent peaks along the meridian projection and uses the median
    spacing between consecutive peaks as the M1 initial guess. This is more
    robust than picking a single peak (e.g. M3) when peaks are missing or
    mis-ranked by prominence, since layer lines are evenly spaced by ~M1.
    """
    peaks, _ = find_peaks(meridian_half[rmin:], prominence=1)
    peaks = [p + rmin for p in peaks]
    if len(peaks) < 2:
        return None
    spacings = np.diff(sorted(peaks))
    spacings = spacings[spacings >= 20]
    if len(spacings) == 0:
        return None
    m1 = np.median(spacings)
    return int(round(m1))


def find_m_peak_auto(img, m=1, rmin=10, intensity=False):
    meridian_half = get_projection(img, gap=2, orientation=1, avg=True, half=True)
    m1 = find_m1_peak(meridian_half, rmin=rmin)
    if m1 is None:
        return 0
    pos = m1 * m
    if intensity:
        pos = int(min(pos, len(meridian_half) - 1))
        return meridian_half[pos]
    return pos


def find_equator_height_auto(meridian_half, rmin=0, smooth_sigma=2, grad_frac=0.05):
    """Estimate the equatorial band half-height from a meridian profile.

    ``meridian_half`` is the intensity along the meridian (vertical) axis as a
    function of distance from the equator (index 0 == equator). The equatorial
    reflection is steep: intensity is high at the equator and falls off rapidly
    with distance, then flattens into the background tail. This returns the
    radius at which that steep fall-off flattens out -- i.e. the outer edge of
    the equatorial band. It locates the steepest point of the (smoothed)
    profile and walks outward until the slope magnitude drops below
    ``grad_frac`` of the steepest slope.

    Returns ``None`` when the profile is too short or has no discernible slope.
    """
    prof = np.asarray(meridian_half, dtype=np.float64)
    if prof.size < 3:
        return None
    if smooth_sigma and smooth_sigma > 0:
        prof = gaussian_filter(prof, sigma=smooth_sigma)

    grad = np.abs(np.gradient(prof))
    if rmin >= grad.size - 1:
        rmin = 0
    i_steep = int(np.argmax(grad[rmin:]) + rmin)
    peak_slope = grad[i_steep]
    if peak_slope <= 0:
        return None

    thresh = grad_frac * peak_slope
    h = i_steep
    while h < grad.size - 1 and grad[h] > thresh:
        h += 1
    return int(h)


def find_fwhm(histogram, peak_index=None, rel_height=0.5):
    hist_array = np.array(histogram)

    if peak_index is None:
        peaks, _ = find_peaks(hist_array)
        if len(peaks) == 0:
            return None
        peak_index = peaks[np.argmax(hist_array[peaks])]
    try:
        widths, _, _, _ = peak_widths(hist_array, [peak_index], rel_height=rel_height)

        fwhm = widths[0]

    except Exception as e:
        print(f"Error calculating FWHM: {e}")
        return 5

    return fwhm


def find_n_most_prominent_peaks(histogram, n=3, rmin=0):
    histogram = histogram[rmin:]
    hist_array = np.array(histogram)
    peaks, properties = find_peaks(hist_array, prominence=1)
    prominences = properties["prominences"]

    sorted_indices = np.argsort(prominences)[::-1]
    top_n_peak_indices = peaks[sorted_indices[:n]]

    top_n_peak_values = hist_array[top_n_peak_indices]
    top_n_peak_indices = [p + rmin for p in top_n_peak_indices]  # adjust indices
    return top_n_peak_indices, top_n_peak_values


def create_peak_mask(image_shape, peak_positions, peak_width=5, center=None):
    mask = np.ones(image_shape, dtype=bool)
    if center is not None:
        h_center, v_center = center
    else:
        h_center = image_shape[0] // 2
        v_center = image_shape[1] // 2

    for pos in peak_positions:
        mask[
            h_center - peak_width // 2 : h_center + peak_width // 2,
            v_center - pos - peak_width // 2 : v_center - pos + peak_width // 2,
        ] = False
        mask[
            h_center - peak_width // 2 : h_center + peak_width // 2,
            v_center + pos - peak_width // 2 : v_center + pos + peak_width // 2,
        ] = False
    return mask.astype(int)


def find_first_valley(histogram, start=0, end=None):
    hist_array = np.array(histogram)
    if end is None:
        end = len(hist_array)
    for i in range(start + 1, end):
        if hist_array[i] > hist_array[i - 1]:
            return i - 1
    return None


def get_radial_average_rmax(img, rmax, band_width=10):
    center_y, center_x = np.array(img.shape) / 2
    y, x = np.indices(img.shape)
    r = np.sqrt((x - center_x) ** 2 + (y - center_y) ** 2)
    mask = (r >= rmax - band_width) & (r < rmax)
    return np.mean(img[mask])


def find_i0_i1_peaks_auto(img, rmin=10, intensity=False):
    equator_half = get_projection(img, gap=2, orientation=0, avg=True, half=True)
    i0, i1 = find_i0_i1_peaks(equator_half, rmin=rmin)
    if intensity:
        return equator_half[i0], equator_half[i1]
    return i0, i1


def find_i0_i1_peaks(equator_half, rmin=10):
    peaks, properties = find_peaks(equator_half[rmin:], prominence=1)
    peaks = [p + rmin for p in peaks]  # adjust indices
    if len(peaks) < 2:
        fallback = rmin
        return (peaks[0] if peaks else fallback), fallback
    prominences = properties["prominences"]
    sorted_indices = np.argsort(prominences)[::-1]
    i0 = peaks[sorted_indices[0]]
    i1 = peaks[sorted_indices[1]]
    return i0, i1


def get_layer_lines(m1, start_num=0, num_lines=5):
    layer_lines = [m1 * (i + 1) for i in range(start_num, start_num + num_lines)]
    return layer_lines


# ========================= Masks ==========================


def create_rectangle_mask(height, width, x_length=None, y_height=None):
    center_x = width // 2
    center_y = height // 2

    x_length = width if x_length is None else x_length
    y_height = height if y_height is None else y_height
    mask = np.ones(shape=(height, width))
    mask[
        center_y - y_height // 2 : center_y + y_height // 2,
        center_x - x_length // 2 : center_x + x_length // 2,
    ] = 0
    return mask.astype(int)


def create_circular_mask(height, width, inside=True, diameter=None, radius=None):
    """
    Create a 2D numpy array mask with a circle of 1s in the center.

    Parameters:
    width (int): Width of the output array
    height (int): Height of the output array
    inside (bool): If True, mask is 1 inside the circle, 0 outside. If False, mask is 1 outside the circle, 0 inside.
    diameter (int): Diameter of the circle in pixels
    """
    y, x = np.ogrid[:height, :width]
    center_x = width // 2
    center_y = height // 2
    if radius is None:
        radius = diameter / 2

    mask = (x - center_x) ** 2 + (y - center_y) ** 2 <= radius**2
    mask = mask.astype(int)
    mask = mask if inside else 1 - mask
    return mask


def create_layer_lines_mask(height, width, layer_lines=[], width_line=5):
    y, x = np.ogrid[:height, :width]
    center_x = width // 2
    center_y = height // 2
    mask = np.ones(shape=(height, width))
    for i in range(len(layer_lines)):
        line = layer_lines[i]
        if isinstance(width_line, list):
            width_line_i = width_line[i]
        else:
            width_line_i = width_line
        mask[center_y - line - width_line_i : center_y - line + width_line_i, :] = 0
        mask[center_y + line - width_line_i : center_y + line + width_line_i, :] = 0
    return mask.astype(int)


# ======================== Synthetic Structure ==========================
class ArtificialData:
    def __init__(self, image_shape=(1000, 1000), point_x=None, point_y=None):
        self.image_shape = image_shape
        self.height = self.image_shape[0]
        self.width = self.image_shape[1]

        self.center_x = self.width // 2
        self.center_y = self.height // 2

        # place data at the center of the image by default
        if point_x is None:
            self.point_x = self.center_x
        else:
            self.point_x = point_x
        if point_y is None:
            self.point_y = self.center_y
        else:
            self.point_y = point_y


class MaskArtificialData(ArtificialData):
    def __init__(self, image_shape=(1000, 1000)):
        super().__init__(image_shape)
        self.mask = np.zeros(shape=image_shape)

    def define_parameters(self, sigma_x=25, sigma_y=5, mult_x=3, mult_y=7):
        self.sigma_x = sigma_x
        self.sigma_y = sigma_y
        self.mult_x = mult_x
        self.mult_y = mult_y

        self.distance_x = int(self.sigma_x * self.mult_x)
        self.distance_y = int(self.sigma_y * self.mult_y)

    def create_image(self, point_x, point_y):
        self.point_x = point_x
        self.point_y = point_y
        start_y = max(0, self.point_y - self.distance_y)
        end_y = min(self.height, self.point_y + self.distance_y)
        start_x = max(0, self.point_x - self.distance_x)
        end_x = min(self.width, self.point_x + self.distance_x)
        self.mask[start_y:end_y, start_x:end_x] = 1

    def get_mask(self):
        return self.mask


class GaussianArtificialData(ArtificialData):
    def __init__(self, image_shape=(1000, 1000)):
        super().__init__(image_shape)
        self.image = np.zeros(shape=image_shape)

    def define_parameters(self, sigma_x=25, sigma_y=5, amplitude=5000):
        self.sigma_x = sigma_x
        self.sigma_y = sigma_y
        self.amplitude = amplitude

    def pre_compute_kernel(self):
        self.kernel_width = int(
            6 * self.sigma_x
        )  # 6 sigma should cover ~99.7% of distribution
        self.kernel_height = int(6 * self.sigma_y)
        kx = np.arange(self.kernel_width) - self.kernel_width // 2
        ky = np.arange(self.kernel_height) - self.kernel_height // 2
        KX, KY = np.meshgrid(kx, ky)
        self.gaussian_kernel = self.amplitude * np.exp(
            -(KX**2 / (2 * self.sigma_x**2) + KY**2 / (2 * self.sigma_y**2))
        )

    def create_image(self, point_x, point_y):
        self.point_x = point_x
        self.point_y = point_y

        x_start = max(0, self.point_x - self.kernel_width // 2)
        x_end = min(self.image.shape[1], self.point_x + self.kernel_width // 2)
        y_start = max(0, self.point_y - self.kernel_height // 2)
        y_end = min(self.image.shape[0], self.point_y + self.kernel_height // 2)

        kx_start = max(0, self.kernel_width // 2 - self.point_x)
        kx_end = kx_start + (x_end - x_start)
        ky_start = max(0, self.kernel_height // 2 - self.point_y)
        ky_end = ky_start + (y_end - y_start)

        self.image[y_start:y_end, x_start:x_end] += self.gaussian_kernel[
            ky_start:ky_end, kx_start:kx_end
        ]

    def apply_intencity_decrease(self):
        h, w = self.image.shape[:2]
        y, x = np.ogrid[:h, :w]
        cy, cx = h / 2, w / 2
        dist_from_center = np.sqrt((y - cy) ** 2 + (x - cx) ** 2)

        epsilon = 1e-6
        dist_from_center = np.maximum(dist_from_center, epsilon)

        self.radial_mask = 1 / dist_from_center
        self.radial_mask = np.clip(self.radial_mask, 0, 1)

        self.faded_image = self.image * self.radial_mask
        return self.faded_image

    def get_radial_mask(self):
        return self.radial_mask

    def get_original_image(self):
        return self.image

    def get_faded_image(self):
        return self.faded_image


def get_grid(
    image_shape=(1000, 1000),
    step_x=10,
    step_y=10,
    offset_x=None,
    offset_y=None,
    fold=True,
):
    """
    Grid for artificial data placement. Assumes QF image.

    """
    width = image_shape[1]
    height = image_shape[0]

    if image_shape[1] % 2 == 0:
        center_x_right = int(np.ceil(image_shape[1] / 2))
        center_x_left = center_x_right - 1
    else:
        center_x_left = center_x_right = image_shape[1] // 2

    if image_shape[0] % 2 == 0:
        center_y_bottom = int(np.ceil(image_shape[0] / 2))
        center_y_top = center_y_bottom - 1
    else:
        center_y_top = center_y_bottom = image_shape[0] // 2

    grid = []

    if offset_x is None:
        offset_x = step_x // 2
    if offset_y is None:
        offset_y = step_y // 2

    # Top-left quadrant
    for i in range(center_x_left - offset_x, 0, -step_x):
        for j in range(center_y_top - offset_y, 0, -step_y):
            grid.append((i, j))

    if fold:
        return grid

    # Top-right quadrant
    for i in range(center_x_right + offset_x, width, step_x):
        for j in range(center_y_bottom + offset_y, height, step_y):
            grid.append((i, j))

    # Bottom-left quadrant
    for i in range(center_x_left - offset_x, 0, -step_x):
        for j in range(center_y_bottom + offset_y, height, step_y):
            grid.append((i, j))

    # Bottom-right quadrant
    for i in range(center_x_right + offset_x, width, step_x):
        for j in range(center_y_top - offset_y, 0, -step_y):
            grid.append((i, j))

    return grid


# ===================== Loss Metrics ======================


def _coerce_fraction_mean(value, default):
    """Accept legacy percent means (e.g. 20) or fractions (e.g. 0.2)."""
    if value is None:
        return default
    try:
        numeric = float(value)
    except (TypeError, ValueError):
        return default
    if numeric > 1.0:
        return numeric / 100.0
    return numeric


def prepare_synthetic_eval_pair(
    syn_fold_syn, syn_fold_base, synthetic_data, synthetic_mask, gen_mask=None
):
    """
    Build fold-sized arrays for synthetic-preservation metrics.

    ``syn_str`` is the faded injection template (top-left quadrant of
    ``synthetic_data``). ``syn_img`` is the recovered signal after background
    subtraction: ``BgSubFold_syn - BgSubFold`` when a baseline fold exists.
    """
    if syn_fold_syn is None or synthetic_data is None or synthetic_mask is None:
        return None, None, None

    syn_fold_syn = np.asarray(syn_fold_syn, dtype=np.float64)
    h, w = syn_fold_syn.shape[:2]
    syn_str = np.asarray(synthetic_data, dtype=np.float64)[:h, :w]
    syn_mask = np.asarray(synthetic_mask)[:h, :w]
    gen_mask = np.asarray(gen_mask)[:h, :w]

    if syn_fold_base is not None:
        syn_fold_base = np.asarray(syn_fold_base, dtype=np.float64)[:h, :w]
        syn_img = syn_fold_syn[:h, :w] - syn_fold_base
    else:
        syn_img = syn_fold_syn[:h, :w].copy()

    return syn_img, syn_str, syn_mask, gen_mask


MEAN_METRIC_VALUES = {
    "SHARE_NON_BASELINE_MEAN": 0.34,
    "MSE_SYN_MEAN": 0.0142451,
    "SMOOTH_MEAN": 0.00148682,
    "SHARE_NEG_SYN_MEAN": 0.513271,
    "SHARE_NEG_CON_MEAN": 0.188804,
}

WEIGHTS = {
    "MSE": 0.01,
    "Share_Neg_Synthetic": 0.05,
    "Share_Non_Baseline": 0.8,
    "Share_Neg_Connected": 0.05,
    "Smoothness": 0.1,
}


def full_eval_metrics(
    dimg,
    dbg,
    syn_img,
    syn_str,
    syn_mask,
    gen_mask,
    gen_mask_fold,
    baseline_value,
    min_neg_con_pixels=9,
    normalize_metrics=True,
    mean_metric_values=None,
    metric_weights=None,
):
    if syn_str is None or syn_mask is None:
        mse = 0
        share_neg_synthetic = 0
    else:
        mse = artificial_data_offset_mse(
            syn_img, syn_str, syn_mask, gen_mask_fold, normalize=True
        )
        share_neg_synthetic = share_neg_syn(syn_img, syn_mask, gen_mask_fold)

    share_non_baseline_pixels = share_non_baseline(dimg, baseline_value, gen_mask)
    share_neg_connected = share_neg_con(dimg, gen_mask, min_pixels=min_neg_con_pixels)
    smoothness_value = smoothness(dimg, dbg, gen_mask)

    mean_values = dict(MEAN_METRIC_VALUES)
    if isinstance(mean_metric_values, dict):
        mean_values.update(mean_metric_values)

    weights = dict(WEIGHTS)
    if isinstance(metric_weights, dict):
        weights.update(metric_weights)

    if normalize_metrics:
        mse = mse / mean_values["MSE_SYN_MEAN"]
        share_neg_synthetic = share_neg_synthetic / _coerce_fraction_mean(
            mean_values["SHARE_NEG_SYN_MEAN"], MEAN_METRIC_VALUES["SHARE_NEG_SYN_MEAN"]
        )
        share_non_baseline_pixels = share_non_baseline_pixels / _coerce_fraction_mean(
            mean_values["SHARE_NON_BASELINE_MEAN"],
            MEAN_METRIC_VALUES["SHARE_NON_BASELINE_MEAN"],
        )
        share_neg_connected = share_neg_connected / _coerce_fraction_mean(
            mean_values["SHARE_NEG_CON_MEAN"], MEAN_METRIC_VALUES["SHARE_NEG_CON_MEAN"]
        )
        smoothness_value = smoothness_value / mean_values["SMOOTH_MEAN"]

    loss = (
        mse * weights["MSE"]
        + share_neg_synthetic * weights["Share_Neg_Synthetic"]
        + share_non_baseline_pixels * weights["Share_Non_Baseline"]
        + share_neg_connected * weights["Share_Neg_Connected"]
        + smoothness_value * weights["Smoothness"]
    )

    metrics = {
        "MSE": mse,
        "Share_Neg_Synthetic": share_neg_synthetic,
        "Share_Non_Baseline": share_non_baseline_pixels,
        "Share_Neg_Connected": share_neg_connected,
        "Smoothness": smoothness_value,
        "Loss": loss,
    }

    return metrics


def artificial_data_mse(
    dimg, syn_str, syn_mask, gen_mask=None, normalize=True, eps=1e-12
):
    """
    Gain-invariant NMSE on masked pixels: ||a - alpha*b||^2 / ||b||^2 with
    alpha = (a·b) / ||b||^2. Negative values are clipped to zero so this
    scores positive-pattern recovery only; oversubtraction uses share_neg_syn.
    ``normalize`` is kept for API compatibility.
    """
    # del gen_mask  # unused; calibration uses MSE_SYN_MEAN in full_eval_metrics
    mask = gen_mask * syn_mask
    m = mask.astype(bool)
    if not np.any(m):
        return 0.0
    a = np.maximum(dimg[m].astype(np.float64), 0.0)
    b = np.maximum(syn_str[m].astype(np.float64), 0.0)
    denom_ref = np.dot(b, b) + eps
    if denom_ref <= eps:
        return 0.0
    alpha = np.dot(a, b) / denom_ref
    residual = a - alpha * b
    nmse = np.sum(residual**2) / denom_ref
    if not normalize:
        return float(np.sum(residual**2) / max(np.sum(m), 1))
    return float(nmse)


def artificial_data_offset_mse(
    dimg, syn_str, syn_mask, gen_mask=None, normalize=True, eps=1e-12
):
    """
    Offset-invariant (additive-invariant) NMSE on masked pixels.

    Fits a constant offset c that minimizes ||(a - c) - b||^2 on masked pixels,
    then reports ||(a - c) - b||^2 / ||b||^2. Negative values are clipped to
    zero so this scores positive-pattern recovery only.
    """
    # Keep mask semantics consistent with artificial_data_mse
    if gen_mask is None:
        mask = syn_mask
    else:
        mask = gen_mask * syn_mask

    m = np.asarray(mask).astype(bool)
    if not np.any(m):
        return 0.0

    a = np.maximum(np.asarray(dimg)[m].astype(np.float64), 0.0)
    b = np.maximum(np.asarray(syn_str)[m].astype(np.float64), 0.0)

    # Best constant offset in least squares: c = mean(a - b)
    c = float(np.mean(a - b)) if a.size else 0.0
    residual = (a - c) - b

    denom_ref = float(np.dot(b, b) + eps)
    if denom_ref <= eps:
        return 0.0

    nmse = float(np.sum(residual**2) / denom_ref)
    if not normalize:
        return float(np.sum(residual**2) / max(np.sum(m), 1))
    return nmse


def share_neg_syn(syn_img, syn_mask, gen_mask=None):
    """Fraction of synthetic-mask pixels with negative recovered signal."""
    mask = gen_mask * syn_mask
    m = mask.astype(bool)
    if not np.any(m):
        return 0.0
    a = syn_img[m].astype(np.float64)
    neg_pixels = np.sum(a < 0)
    total_pixels = np.sum(m)
    return float(neg_pixels / max(total_pixels, 1))


# def share_neg_gen(dimg, mask_equator):
#     dimg = dimg * mask_equator
#     neg_pixels = np.sum(dimg < 0)
#     total_pixels = np.sum(mask_equator)
#     share_neg = neg_pixels / total_pixels
#     return share_neg


def share_non_baseline(dimg, baseline_value, mask_equator):
    dimg = dimg * mask_equator
    non_baseline_pixels = np.sum(dimg > baseline_value)
    total_pixels = np.sum(mask_equator)
    share_non_baseline = non_baseline_pixels / total_pixels
    return share_non_baseline


def share_neg_con(dimg, mask_equator, min_pixels):
    if mask_equator is None:
        return 0.0

    dimg = dimg * mask_equator
    neg_mask = dimg < 0
    structure = ndimage.generate_binary_structure(2, 1)
    labeled, _ = ndimage.label(neg_mask, structure=structure)
    component_areas = np.bincount(labeled.ravel())
    labels_to_keep = np.where(component_areas >= min_pixels)[0]
    labels_to_keep = labels_to_keep[labels_to_keep != 0]
    filtered_mask = np.isin(labeled, labels_to_keep)

    neg_pixels = np.sum(filtered_mask > 0)
    total_pixels = np.sum(mask_equator > 0)
    return float(neg_pixels / max(total_pixels, 1))


def smoothness(dimg, dbg, mask_equator):
    if mask_equator is None:
        return 0.0

    mask = mask_equator > 0
    dy = np.abs(dbg[:-1, :] - dbg[1:, :])
    row_mask = mask[:-1, :] & mask[1:, :]
    dy = dy * row_mask
    mask_sum = np.sum(mask)
    if mask_sum <= 0:
        return 0.0
    mean_intensity = np.sum((dimg + dbg) * mask_equator) / mask_sum
    if mean_intensity <= 0:
        return 0.0
    smoothness_value = np.sum(dy) / (mask_sum * mean_intensity)
    return float(smoothness_value)


def evaluate_loss(
    dimg,
    dbg,
    syn_img,
    syn_srt,
    syn_mask,
    gen_mask,
    gen_mask_fold,
    equator_mask,
    baseline,
    mean_metric_values=None,
    metric_weights=None,
    return_details=False,
):

    normalized_metrics = full_eval_metrics(
        dimg,
        dbg,
        syn_img=syn_img,
        syn_str=syn_srt,
        syn_mask=syn_mask,
        gen_mask=gen_mask,
        gen_mask_fold=gen_mask_fold,
        baseline_value=baseline,
        mean_metric_values=mean_metric_values,
        metric_weights=metric_weights,
    )

    raw_metrics = full_eval_metrics(
        dimg,
        dbg,
        syn_img=syn_img,
        syn_str=syn_srt,
        syn_mask=syn_mask,
        gen_mask=gen_mask,
        gen_mask_fold=gen_mask_fold,
        baseline_value=baseline,
        normalize_metrics=False,
        mean_metric_values=mean_metric_values,
        metric_weights=metric_weights,
    )

    equator_mask_reverse = 1 - equator_mask
    h, w = syn_mask.shape[:2]
    equator_mask_reverse_fold = equator_mask_reverse[:h, :w]

    normal_equator_metrics = full_eval_metrics(
        dimg,
        dbg,
        syn_img=syn_img,
        syn_str=syn_srt,
        syn_mask=syn_mask,
        gen_mask_fold=equator_mask_reverse_fold,
        gen_mask=equator_mask_reverse,
        baseline_value=baseline,
        mean_metric_values=mean_metric_values,
        metric_weights=metric_weights,
    )

    raw_equator_metrics = full_eval_metrics(
        dimg,
        dbg,
        syn_img=syn_img,
        syn_str=syn_srt,
        syn_mask=syn_mask,
        normalize_metrics=False,
        gen_mask=equator_mask_reverse,
        gen_mask_fold=equator_mask_reverse_fold,
        baseline_value=baseline,
        mean_metric_values=mean_metric_values,
        metric_weights=metric_weights,
    )


    if return_details:
        return {
            "loss": normalized_metrics["Loss"],
            "metrics_normalized": normalized_metrics,
            "metrics_raw": raw_metrics,
            "metrics_equator_raw": raw_equator_metrics,
            "metrics_equator_normalized": normal_equator_metrics,
            "metric_weights": (
                metric_weights if metric_weights is not None else dict(WEIGHTS)
            ),
        }

    return normalized_metrics["Loss"]


def compute_loss_from_raw(raw_metrics, mean_metric_values=None, metric_weights=None):
    if not isinstance(raw_metrics, dict):
        return np.inf

    mean_values = dict(MEAN_METRIC_VALUES)
    if isinstance(mean_metric_values, dict):
        mean_values.update(mean_metric_values)

    weights = dict(WEIGHTS)
    if isinstance(metric_weights, dict):
        weights.update(metric_weights)

    mse = raw_metrics.get("MSE", 0.0) / mean_values["MSE_SYN_MEAN"]
    share_neg_synthetic = raw_metrics.get(
        "Share_Neg_Synthetic", 0.0
    ) / _coerce_fraction_mean(
        mean_values["SHARE_NEG_SYN_MEAN"], MEAN_METRIC_VALUES["SHARE_NEG_SYN_MEAN"]
    )
    share_non_baseline = raw_metrics.get(
        "Share_Non_Baseline", 0.0
    ) / _coerce_fraction_mean(
        mean_values["SHARE_NON_BASELINE_MEAN"],
        MEAN_METRIC_VALUES["SHARE_NON_BASELINE_MEAN"],
    )
    share_neg_connected = raw_metrics.get(
        "Share_Neg_Connected", 0.0
    ) / _coerce_fraction_mean(
        mean_values["SHARE_NEG_CON_MEAN"], MEAN_METRIC_VALUES["SHARE_NEG_CON_MEAN"]
    )
    smoothness_value = raw_metrics.get("Smoothness", 0.0) / mean_values["SMOOTH_MEAN"]

    loss = (
        mse * weights["MSE"]
        + share_neg_synthetic * weights["Share_Neg_Synthetic"]
        + share_non_baseline * weights["Share_Non_Baseline"]
        + share_neg_connected * weights["Share_Neg_Connected"]
        + smoothness_value * weights["Smoothness"]
    )

    return loss


def _to_serializable(value):
    if isinstance(value, np.generic):
        return value.item()
    if isinstance(value, tuple):
        return [_to_serializable(v) for v in value]
    if isinstance(value, list):
        return [_to_serializable(v) for v in value]
    if isinstance(value, dict):
        return {str(k): _to_serializable(v) for k, v in value.items()}
    return value


def _build_method_params(method, values):
    params = {}
    keys = list(method_params[method].keys())
    for i, key in enumerate(keys):
        params[key] = values[i]
    return params


def _build_raw_metrics_cache_key(method, values, params, kwargs):
    payload = {
        "method": method,
        "values": _to_serializable(list(values)),
        "params": _to_serializable(params),
        "image_id": kwargs.get("image_id"),
        "downsample_factor": kwargs.get("downsample_factor"),
        "smooth_image": kwargs.get("smooth_image"),
        "evaluation_baseline": kwargs.get("evaluation_baseline"),
        "synthetic_params": {
            "freq": kwargs.get("freq"),
            "synthetic_amplitude": kwargs.get("synthetic_amplitude"),
            "synthetic_sigma_x": kwargs.get("synthetic_sigma_x"),
            "synthetic_sigma_y": kwargs.get("synthetic_sigma_y"),
            "tmp_rmin": kwargs.get("tmp_rmin"),
            "rmin": kwargs.get("rmin"),
            "rmax": kwargs.get("rmax"),
            "tmp_center": _to_serializable(kwargs.get("tmp_center")),
        },
        "evaluation_mask_params": {
            "equator_mask_height": kwargs.get("equator_mask_height"),
            "n_peaks": kwargs.get("n_peaks"),
            "equator_center_beam_width": kwargs.get("equator_center_beam_width"),
            "layer_line_width": kwargs.get("layer_line_width"),
            "m1": kwargs.get("m1"),
        },
    }
    return json.dumps(_to_serializable(payload), sort_keys=True)


def _build_result_record(
    method, params, raw_metrics, loss, cache_key, from_cache, mean_metric_values=None
):
    normalized_metrics = {}
    if isinstance(raw_metrics, dict):
        mean_values = dict(MEAN_METRIC_VALUES)
        if isinstance(mean_metric_values, dict):
            mean_values.update(mean_metric_values)

        normalized_metrics = {
            "MSE": raw_metrics.get("MSE", 0.0) / mean_values["MSE_SYN_MEAN"],
            "Share_Neg_Synthetic": raw_metrics.get("Share_Neg_Synthetic", 0.0)
            / _coerce_fraction_mean(
                mean_values["SHARE_NEG_SYN_MEAN"],
                MEAN_METRIC_VALUES["SHARE_NEG_SYN_MEAN"],
            ),
            "Share_Non_Baseline": raw_metrics.get("Share_Non_Baseline", 0.0)
            / _coerce_fraction_mean(
                mean_values["SHARE_NON_BASELINE_MEAN"],
                MEAN_METRIC_VALUES["SHARE_NON_BASELINE_MEAN"],
            ),
            "Share_Neg_Connected": raw_metrics.get("Share_Neg_Connected", 0.0)
            / _coerce_fraction_mean(
                mean_values["SHARE_NEG_CON_MEAN"],
                MEAN_METRIC_VALUES["SHARE_NEG_CON_MEAN"],
            ),
            "Smoothness": raw_metrics.get("Smoothness", 0.0)
            / mean_values["SMOOTH_MEAN"],
        }

    values_str = "_".join([str(params[k]) for k in params.keys()])
    result = dict(normalized_metrics)
    result.update(
        {
            "Loss": loss,
            "method": method,
            "params": values_str,
            "params_dict": dict(params),
            "raw_metrics": dict(raw_metrics) if isinstance(raw_metrics, dict) else {},
            "cache_key": cache_key,
            "from_cache": bool(from_cache),
        }
    )
    return result


def _build_cache_record(method, params, raw_metrics, cache_key, kwargs):
    return {
        "method": method,
        "params": _to_serializable(params),
        "raw_metrics": _to_serializable(raw_metrics),
        "cache_key": cache_key,
        "processing": {
            "downsample_factor": kwargs.get("downsample_factor"),
            "smooth_image": kwargs.get("smooth_image"),
        },
        "evaluation": {
            "evaluation_baseline": kwargs.get("evaluation_baseline"),
            "freq": kwargs.get("freq"),
            "synthetic_amplitude": kwargs.get("synthetic_amplitude"),
            "synthetic_sigma_x": kwargs.get("synthetic_sigma_x"),
            "synthetic_sigma_y": kwargs.get("synthetic_sigma_y"),
        },
    }


# ========================= Background Removal ==========================


def upsampleImage(img, factor=2):
    if factor > 1:
        h, w = img.shape[0] * factor, img.shape[1] * factor
        img = cv2.resize(img, (w, h), interpolation=cv2.INTER_CUBIC)
    return img


def padToShape(img, target_shape=None):
    t_h, t_w = target_shape
    # print(f"Image size: {img.shape}, Pad to target size: {target_shape}")

    if img.shape[0] < t_h:
        pad_h = t_h - img.shape[0]
        img = np.pad(img, ((pad_h, 0), (0, 0)), mode="edge")
    if img.shape[1] < t_w:
        pad_w = t_w - img.shape[1]
        img = np.pad(img, ((0, 0), (pad_w, 0)), mode="edge")
    # print(f"Image size after padding: {img.shape}")
    return img


def apply2DConvexhull(img, rmin, step=1):
    """
    Apply 2D Convex hull Background Subtraction to average fold
    """
    from ...modules import QF_utilities as qfu

    center = [img.shape[1] - 1, img.shape[0] - 1]
    rmax = img.shape[0] + 10

    hist_x = list(np.arange(rmin, rmax + 1))
    pchiplines = []

    det = "agilent_titan"
    npt_rad = int(distance(center, (0, 0)))
    ai = AzimuthalIntegrator(detector=det)
    ai.setFit2D(100, center[0], center[1])

    integration_method = IntegrationMethod.select_one_available(
        "csr", dim=1, default="csr", degradable=True
    )
    step = 1 if step not in [0.5, 1, 2, 3, 5, 9, 10, 15, 18] else step
    for deg in np.arange(180, 270 + step, step):

        if deg == 180:
            start_deg = 180
            end_deg = 180 + step / 2
        elif deg >= 270:
            start_deg = 270 - step / 2
            end_deg = 270
        else:
            start_deg = deg - step / 2
            end_deg = deg + step / 2

        # Integrate the image and base image to get the volume
        _, I = ai.integrate1d(
            img,
            npt_rad,
            unit="r_mm",
            method=integration_method,
            azimuth_range=(start_deg, end_deg),
            correctSolidAngle=False,
        )
        hist_y = I[int(rmin) : int(rmax + 1)]
        hist_y = list(np.concatenate((hist_y, np.zeros(len(hist_x) - len(hist_y)))))

        hull_x, hull_y = getHull(hist_x, hist_y)
        y_pchip = pchip(hull_x, hull_y, hist_x)
        pchiplines.append(y_pchip)

    # Smooth each histogram by radius
    pchiplines = np.array(pchiplines, dtype="float32")
    pchiplines2 = convolve1d(pchiplines, [1, 2, 1], axis=0) / 4.0

    # Smooth between neighboring histograms
    pchiplines3 = weighted_neighborhood_average(pchiplines2, weights=[0.25, 0.5, 0.25])

    # Produce Background from each pchip line
    background = qfu.make2DConvexhullBG2(
        pchiplines3, img.shape[1], img.shape[0], center[0], center[1], rmin, rmax, step
    )

    # Smooth background image by gaussian filter
    s = 10
    w = 4
    t = (((w - 1.0) / 2.0) - 0.5) / s
    background = gaussian_filter(background, sigma=s, truncate=t)
    return background


def applyWhiteTophat(img, radius):
    """
    Fast white top-hat using OpenCV
    """
    img32 = np.asarray(img, dtype=np.float32)
    r = int(round(radius))
    ksize = max(1, 2 * r + 1)
    kernel = cv2.getStructuringElement(cv2.MORPH_ELLIPSE, (ksize, ksize))
    tophat = cv2.morphologyEx(
        img32, cv2.MORPH_TOPHAT, kernel, borderType=cv2.BORDER_REPLICATE
    )
    return img - tophat


def applySmoothedBGSub(
    fold, fwhm=15, boxcar_x=15, boxcar_y=15, cycles=250, typ="gauss"
):
    """
    Apply the Iterative Low Pass Filter Background Subtraction.
    :param typ: type of the subtraction, default to 'gauss', other option is 'boxcar'
    """

    img = makeFullImage(fold)

    # if "roi_rad" in self.info: # if roi_rad is specified, use it
    #     roi_rad = int(self.info["roi_rad"])
    #     center_x = int(center[0])
    #     center_y = int(center[1])
    #     img = img[center_y - roi_rad:center_y + roi_rad, center_x - roi_rad:center_x + roi_rad]

    img = img.astype("float32")
    width = img.shape[1]
    height = img.shape[0]

    if typ == "gauss":
        filter_type = "gaussian"
        kernel_size = (fwhm, fwhm)
        if kernel_size[0] % 2 == 0:
            kernel_size = (kernel_size[0] + 1, kernel_size[1] + 1)
        sigmaX = 0
    else:
        filter_type = "boxcar"
        kernel_size = (boxcar_x, boxcar_y)
        sigmaX = 0  # Set to zero for boxcar filter

    tension = None  # Not used in the function
    edge_background = None  # You can provide edge background if available

    background = replicate_bcksmooth(
        image=img,
        max_iterations=cycles,
        filter_type=filter_type,
        kernel_size=kernel_size,
        sigmaX=sigmaX,
        tension=tension,
        edge_background=edge_background,
    )

    background[np.isnan(background)] = 0.0
    background = np.array(background, "float32")
    background = background.reshape((height, width))

    # # replacing values that fall outside the roi_rad with the original values fromthe image
    # if "roi_rad" in self.info:
    #     background = background[:height//2, :width//2]
    #     pad_y = max((fold.shape[0] - background.shape[0]), 0)
    #     pad_x = max((fold.shape[1] - background.shape[1]), 0)
    #     background = np.pad(background, ((pad_y, 0), (pad_x, 0)), 'constant', constant_values=0)
    # else:
    #     background = background[:fold.shape[0], :fold.shape[1]]

    background = background[: fold.shape[0], : fold.shape[1]]
    return background


def applyCircularlySymBGSub2(
    fold, rmin, radial_bin=10, smooth=5, pc1=0, pc2=25, tension=1
):
    """
    Apply Circular Background Subtraction to average fold, and save the result to BgSubFold
    """

    img = makeFullImage(fold)
    img = img.astype("float32")
    width = img.shape[1]
    height = img.shape[0]

    ad = np.ravel(img)
    rmax = width + 1

    pc1 = pc1 / 100.0
    pc2 = pc2 / 100.0

    # Call the new background subtraction function
    background = replicate_bgcsym2(
        AD=ad,
        width=width,
        height=height,
        dmin=rmin,
        dmax=rmax,
        xc=width / 2.0 - 0.5,
        yc=height / 2.0 - 0.5,
        bin_size=radial_bin,
        smooth=smooth,
        tension=tension,
        pc1=pc1,
        pc2=pc2,
    )

    background[np.isnan(background)] = 0.0
    background = np.array(background, dtype=np.float32)
    background = background.reshape((height, width))
    background = background[: fold.shape[0], : fold.shape[1]]

    return background


def applyRovingWindowBGSub(
    fold,
    center,
    win_size_x=15,
    win_size_y=15,
    win_sep_x=10,
    win_sep_y=10,
    smooth=0.1,
    tension=1,
    pc1=0,
    pc2=25,
    bgsub=1,
):
    """
    Apply Roving Window background subtraction
    :return:
    """

    img = makeFullImage(fold)

    # if "roi_rad" in self.info: # if roi_rad is specified, use it
    #     roi_rad = int(self.info["roi_rad"])
    #     center_x = int(center[0])
    #     center_y = int(center[1])
    #     img = img[center_y - roi_rad:center_y + roi_rad, center_x - roi_rad:center_x + roi_rad]

    width = img.shape[1]
    height = img.shape[0]
    img = np.ravel(img)
    buf = np.array(img, "f")

    pc1 = pc1 / 100.0
    pc2 = pc2 / 100.0

    maxdim = width * height
    maxwin = (win_size_x * 2 + 1) * (win_size_y * 2 + 1)

    # Prepare additional parameters for replicate_bgwsrt2
    xb = np.zeros(maxdim, dtype="f")
    yb = np.zeros(maxdim, dtype="f")
    ys = np.zeros(maxdim, dtype="f")  # Check if needed
    ysp = np.zeros(maxdim, dtype="f")  # Check if needed
    wrk = np.zeros(9 * maxdim, dtype="f")  # Workspace array
    bw = np.zeros(maxwin, dtype="f")  # Background window array
    index_bn = np.zeros(maxwin, dtype="int")  # Check if needed
    b = np.zeros(maxdim, dtype="f")  # Background array

    b = replicate_bgwsrt2(
        buf,
        b,
        win_size_x,
        win_size_y,
        win_sep_x,
        win_sep_y,
        smooth,
        tension,
        pc1,
        pc2,
        width,
        height,
        maxdim,
        maxwin,
        xb,
        yb,
        ys,
        ysp,
        wrk,
        bw,
        index_bn,
        0,
        6,
    )
    b = b.reshape((height, width))

    # if "roi_rad" in self.info:
    #     b = b[:height//2, :width//2]
    #     pad_y = max((fold.shape[0] - b.shape[0]), 0)
    #     pad_x = max((fold.shape[1] - b.shape[1]), 0)
    #     b = np.pad(b, ((pad_y, 0), (pad_x, 0)), 'constant', constant_values=0)
    # else:
    #     b = b[:fold.shape[0], :fold.shape[1]]

    b = b[: fold.shape[0], : fold.shape[1]]
    return b


def applyAverageBGSub(fold, mask=None):
    """
    Subtract a constant background equal to the mean intensity of the fold.

    If mask is provided, the mean uses only pixels where mask > 0 (non-masked
    evaluation regions). Falls back to the full-fold mean when no valid pixels
    are found or mask is None.
    """
    if mask is not None:
        mask = np.asarray(mask)
        valid = mask > 0
        if valid.shape != fold.shape:
            valid = (
                cv2.resize(
                    mask.astype(np.float32),
                    (fold.shape[1], fold.shape[0]),
                    interpolation=cv2.INTER_NEAREST,
                )
                > 0
            )
        if np.any(valid):
            mean_val = np.mean(fold[valid])
        else:
            mean_val = np.mean(fold)
    else:
        mean_val = np.mean(fold)
    return np.full_like(fold, mean_val, dtype=np.float32)


def applyBackgroundRemoval(
    method,
    tmp_avg_fold,
    avg_fold,
    tmp_rmin,
    rmin,
    tmp_center,
    params,
    downsample_factor=1,
    mask=None,
):
    """
    Apply background removal
    """
    from ...modules import QF_utilities as qfu

    if method == "None":
        bg = np.zeros_like(avg_fold)
    elif method == "Average":
        bg = applyAverageBGSub(avg_fold, mask=mask)
    elif method == "2D Convexhull":
        bg = apply2DConvexhull(tmp_avg_fold, tmp_rmin, params["degree"])
    elif method == "White-top-hats":
        bg = applyWhiteTophat(tmp_avg_fold, params["tophat"])
    elif method == "Circularly-symmetric":
        bg = applyCircularlySymBGSub2(
            tmp_avg_fold,
            tmp_rmin,
            radial_bin=params["radial_bin"],
            smooth=params["smooth"],
            pc1=params["cirmin"],
            pc2=params["cirmax"],
            tension=params["tension"],
        )
    elif method == "Roving Window":
        bg = applyRovingWindowBGSub(
            tmp_avg_fold,
            tmp_center,
            win_size_x=params["win_size_x"],
            win_size_y=params["win_size_y"],
            win_sep_x=params["win_sep_x"],
            win_sep_y=params["win_sep_y"],
            smooth=params["smooth"],
            tension=params["tension"],
            pc1=params["cirmin"],
            pc2=params["cirmax"],
        )
    elif method == "Smoothed-Gaussian":
        bg = applySmoothedBGSub(
            fold=tmp_avg_fold, fwhm=params["fwhm"], cycles=params["cycles"], typ="gauss"
        )
    elif method == "Smoothed-BoxCar":
        bg = applySmoothedBGSub(
            fold=tmp_avg_fold,
            boxcar_x=params["boxcar_x"],
            boxcar_y=params["boxcar_y"],
            cycles=params["cycles"],
            typ="boxcar",
        )
    else:
        print(
            f"Unknown background removal method: {method}. Not applying background removal."
        )
        bg = np.zeros_like(avg_fold)

    if downsample_factor > 1 and method not in ("None", "Average"):
        bg = upsampleImage(bg, factor=downsample_factor)
    bg = padToShape(bg, avg_fold.shape)

    result = np.array(avg_fold - bg, dtype=np.float32)
    # if method != 'None':
    # result = np.array(avg_fold - bg, dtype=np.float32)
    # result = replaceRmin(result, int(rmin), 0.)
    # else:
    #     result = avg_fold
    return result


def makeFullImage(fold):
    """
    Flip + rotate 4 folds and combine them to 1 image
    :param fold:
    :return: result image
    """
    fold_height = fold.shape[0]
    fold_width = fold.shape[1]

    top_left = fold
    top_right = cv2.flip(fold, 1)

    bottom_left = cv2.flip(fold, 0)
    bottom_right = cv2.flip(bottom_left, 1)

    resultImg = np.zeros((fold_height * 2, fold_width * 2))
    resultImg[0:fold_height, 0:fold_width] = top_left
    resultImg[0:fold_height, fold_width : fold_width * 2] = top_right
    resultImg[fold_height : fold_height * 2, 0:fold_width] = bottom_left
    resultImg[fold_height : fold_height * 2, fold_width : fold_width * 2] = bottom_right

    return resultImg


# ========================= Background Search ==========================


def log(msg):
    """Print with PID so multiprocessing output can be distinguished."""
    print(f"[PID {os.getpid()}] {msg}", flush=True)


def optimize_mp_wrapper(method, **kwargs):
    # top‑level function → picklable by multiprocessing
    try:
        return optimize(method=method, **kwargs)
    except Exception:
        # Some exceptions raised in a worker cannot be pickled back to the
        # parent (scipy's dfitpack.error, for one, lives in a module that
        # cannot be imported by name), which turns any such failure into an
        # opaque MaybeEncodingError with the real traceback lost. Re-raise
        # as a plain RuntimeError carrying the formatted traceback instead.
        raise RuntimeError(
            f"Background optimization failed for method {method!r}:\n"
            + traceback.format_exc()
        ) from None


def _resolve_initial_params(method, overrides):
    """Starting point of the coordinate search, as an ordered value list.

    Defaults come from ``method_params``. ``overrides`` -- the
    ``initial_params`` key of qfsettings.json, carried here on
    ``info['initial_params']`` -- may replace any subset of them, either
    flat::

        "initial_params": {"tophat": 40}

    or keyed by method, for a run that optimizes several methods at once::

        "initial_params": {"White-top-hats": {"tophat": 40}}

    Values are coerced to the type of the default and clipped to
    ``method_bounds`` so a bad entry cannot seed the search outside its
    own search space. Absent / unusable entries fall back to the default,
    which keeps the no-override behavior bit-for-bit identical.
    """
    defaults = method_params[method]
    if not isinstance(overrides, dict):
        overrides = {}
    else:
        per_method = overrides.get(method, None)
        if isinstance(per_method, dict):
            overrides = per_method

    values = []
    for key, default_value in defaults.items():
        value = overrides.get(key, default_value)
        try:
            if isinstance(default_value, int):
                value = int(round(float(value)))
            else:
                value = float(value)
        except (TypeError, ValueError):
            value = default_value
        low, high = method_bounds[method][key]
        values.append(min(max(value, low), high))
    return values


def _stratified_candidate_params(method, n, seed=None):
    """Latin-hypercube-style stratified sample of ``n`` candidate parameter
    vectors within ``method_bounds[method]``.

    Plain random sampling can leave gaps or clusters, especially with only a
    handful of draws. Stratified sampling instead splits each parameter's
    range into ``n`` equal-width strata and draws one value uniformly at
    random from within each stratum, so every stratum is represented exactly
    once per parameter regardless of how the draws happen to land. The ``n``
    values for each parameter are then shuffled independently before being
    paired up across parameters into the ``n`` candidate vectors -- so the
    candidates jointly cover the parameter space with only ``n``
    evaluations, instead of the ``n ** len(params)`` an actual grid would
    need for the same per-axis coverage.

    Parameters listed in ``method_tied_params[method]`` are not drawn at all:
    they copy their leader's drawn value (Roving Window's win_size_y /
    win_sep_y follow win_size_x / win_sep_x, so every candidate window is
    square), clipped into their own bounds in case the two differ.
    """
    defaults = method_params[method]
    bounds = method_bounds[method]
    keys = list(defaults.keys())
    if n <= 0 or not keys:
        return []

    # {follower: leader}; only pairs where both parameters exist for this
    # method are honoured, so a stale entry can never drop a real parameter
    # out of the sample.
    tied = {
        follower: leader
        for follower, leader in method_tied_params.get(method, {}).items()
        if follower in defaults and leader in defaults
    }

    # ``seed`` is passed straight to numpy: None (the default) seeds the
    # generator from OS entropy, so every call -- every image, every method,
    # every re-run -- screens a different set of candidates. An integer makes
    # the draw reproducible, so a whole dataset can be screened against the
    # identical candidate set and any difference in the outcome is the image
    # rather than the draw. The sample also depends on ``n`` and on the
    # method's bounds, so a fixed seed only reproduces a previous run if
    # those match too.
    rng = np.random.default_rng(seed)
    per_param_values = {}
    for key in keys:
        if key in tied:
            # Filled in from its leader below; drawing here would only spend
            # RNG on values that get thrown away.
            continue
        low, high = (float(v) for v in bounds[key])
        edges = np.linspace(low, high, n + 1)
        draws = rng.uniform(edges[:-1], edges[1:])
        rng.shuffle(draws)
        if isinstance(defaults[key], int):
            # Round to the nearest integer, then clip to the integers that
            # actually fall inside the bounds -- ceil(low)/floor(high), not
            # the raw bounds, so an int-typed parameter with fractional
            # bounds (2D Convexhull's degree, bounds [0.5, 2]) can never
            # round down to an out-of-range 0.
            lo_i, hi_i = int(np.ceil(low)), int(np.floor(high))
            if lo_i > hi_i:
                # No integer fits inside the bounds; the default is the only
                # value known to be legal.
                values = [defaults[key]] * n
            else:
                values = [int(min(max(round(float(d)), lo_i), hi_i)) for d in draws]
        else:
            values = [float(min(max(float(d), low), high)) for d in draws]
        # Plain Python scalars, matching what _resolve_initial_params returns,
        # so seeds log readably and reach process_file the same way defaults do.
        per_param_values[key] = values

    for follower, leader in tied.items():
        low, high = (float(v) for v in bounds[follower])
        if isinstance(defaults[follower], int):
            lo_i, hi_i = int(np.ceil(low)), int(np.floor(high))
            if lo_i > hi_i:
                per_param_values[follower] = [defaults[follower]] * n
                continue
            per_param_values[follower] = [
                int(min(max(round(float(v)), lo_i), hi_i))
                for v in per_param_values[leader]
            ]
        else:
            per_param_values[follower] = [
                float(min(max(float(v), low), high))
                for v in per_param_values[leader]
            ]

    return [[per_param_values[key][i] for key in keys] for i in range(n)]


def optimize(method, **kwargs):

    from musclex.utils.qf_defaults import (
        DEFAULT_OPTIMIZATION_STEPS,
        parse_optimization_steps,
        DEFAULT_EARLY_STOP,
        DEFAULT_MAX_ITERATIONS,
        DEFAULT_OPTIMIZE_TIMEOUT,
    )

    steps = kwargs.get("steps", parse_optimization_steps(DEFAULT_OPTIMIZATION_STEPS))
    early_stop = kwargs.get("early_stop", DEFAULT_EARLY_STOP)
    max_iterations = kwargs.get("max_iterations", DEFAULT_MAX_ITERATIONS)
    refine_params = kwargs.get("refine_params", -1)
    timeout_minutes = kwargs.get("optimize_timeout", DEFAULT_OPTIMIZE_TIMEOUT)
    timeout_seconds = float(timeout_minutes) * 60.0 if timeout_minutes else 0.0
    start_time = time.time()
    initial_params = _resolve_initial_params(method, kwargs.get("initial_params", None))
    bounds = list(method_bounds[method].values())
    # Multi-start: screen several candidate starting points and refine the
    # best few instead of committing to a single initial value. Off by
    # default -- it multiplies the number of evaluations by roughly
    # (screening evals) + (top_k full coordinate searches), so it's an
    # opt-in trade of runtime for robustness against local optima.
    multi_start = bool(kwargs.get("multi_start", False))
    multi_start_n_candidates = int(kwargs.get("multi_start_n_candidates", 10))
    multi_start_top_k = int(kwargs.get("multi_start_top_k", 3))
    # Optional RNG seed for the candidate screening (qfsettings.json
    # "multi_start_seed"). None -- the default -- keeps the sampling random
    # per run. An integer pins it, which is what a dataset-wide experiment
    # wants: identical candidate starting points for every image, so the
    # spread in the results is attributable to the images and not to the
    # luck of the draw.
    multi_start_seed = kwargs.get("multi_start_seed", None)
    if multi_start_seed is not None:
        try:
            multi_start_seed = int(multi_start_seed)
        except (TypeError, ValueError):
            log(f">_ Ignoring unusable multi_start_seed={multi_start_seed!r} "
                f"(expected an integer); sampling candidates randomly instead.")
            multi_start_seed = None
    log(f">_ Optimizing with method: {method}. Initial parameters: {initial_params}. "
        f"Parameter bounds: {method_bounds[method]}. multi_start={multi_start}"
        + (f" (n_candidates={multi_start_n_candidates}, top_k={multi_start_top_k}, "
           f"seed={multi_start_seed if multi_start_seed is not None else 'random'})"
           if multi_start else ""))

    all_results = []
    history = {}
    raw_metrics_cache = kwargs.get("raw_metrics_cache", {})
    if not isinstance(raw_metrics_cache, dict):
        raw_metrics_cache = {}
    cache_updates = {}
    # `timed_out` is global: once the timeout fires, the whole search stops,
    # every remaining parameter included. `done` is scoped to the parameter
    # currently being refined (early_stop / max_iterations) and must be reset
    # for each new parameter -- otherwise it stays True from the first
    # parameter that triggers it and every later parameter in param_order
    # gets cut short after a single step-size pass.
    timed_out = False
    # Bookkeeping reported back to the caller (and, from there, to
    # background_metrics.csv): how many refinement iterations the coordinate
    # search ran in total, how many distinct parameter sets it scored, and
    # which condition ended it.
    total_iterations = 0
    stop_reason = None
    param_order = method_order[method]

    def evaluate_candidate(test_params, use_timeout=True):
        params_dict = _build_method_params(method, test_params)
        cache_key = _build_raw_metrics_cache_key(
            method, test_params, params_dict, kwargs
        )
        cached = raw_metrics_cache.get(cache_key, None)
        if isinstance(cached, dict):
            # print("Cached raw metrics found for key: ", cache_key)
            raw_metrics = cached.get("raw_metrics", None)
            if isinstance(raw_metrics, dict):
                loss = compute_loss_from_raw(
                    raw_metrics,
                    mean_metric_values=kwargs.get("mean_metric_values", None),
                    metric_weights=kwargs.get("metric_weights", None),
                )
                result = _build_result_record(
                    method=method,
                    params=params_dict,
                    raw_metrics=raw_metrics,
                    loss=loss,
                    cache_key=cache_key,
                    from_cache=True,
                    mean_metric_values=kwargs.get("mean_metric_values", None),
                )
                return loss, [result]
        # print("No cached raw metrics found for key: ", cache_key)
        if use_timeout:
            loss, result = process_file_with_timeout(
                test_params, method=method, **kwargs
            )
        else:
            loss, result = process_file(test_params, method=method, **kwargs)

        if result:
            result_entry = result[0]
            raw_metrics = result_entry.get("raw_metrics", None)
            if isinstance(raw_metrics, dict):
                cache_record = _build_cache_record(
                    method=method,
                    params=params_dict,
                    raw_metrics=raw_metrics,
                    cache_key=cache_key,
                    kwargs=kwargs,
                )
                raw_metrics_cache[cache_key] = cache_record
                cache_updates[cache_key] = cache_record

        return loss, result

    param_names = list(method_params[method].keys())

    def run_coordinate_search(seed_params, label=""):
        """Run one full coordinate-descent pass starting from ``seed_params``.

        Shares ``history``/``all_results``/``raw_metrics_cache`` with every
        other call in this ``optimize()`` invocation -- including, when
        multi_start is on, every other seed's pass -- so a parameter
        combination evaluated by one seed is never re-evaluated by another,
        and the final "best of everything seen" scan below can pick from
        every run's evaluations, not just the winning one's.
        """
        nonlocal timed_out, total_iterations, stop_reason
        prefix = f"[{label}] " if label else ""
        cur_params = list(seed_params)

        for param_idx in param_order:
            param_name = param_names[param_idx]
            # Whether this parameter's own default is an int (e.g. win_size_x,
            # cycles, fwhm, ...) vs a float (e.g. Circularly-symmetric's smooth,
            # which defaults to 0.1). Mirrors the same type check
            # `_resolve_initial_params` uses. Integer-typed params get their
            # values fed into range()/np.zeros() sizing downstream (see
            # applyRovingWindowBGSub, applySmoothedBGSub) and will raise
            # TypeError if handed a non-integer -- so a fractional step (e.g.
            # the 0.1 step added for smooth) must be skipped for them rather
            # than producing fractional candidates.
            param_is_int = isinstance(method_params[method][param_name], int)
            if timed_out:
                log(f"[DECISION] {prefix}Skipping param_idx={param_idx} ({param_name}): search already timed out.")
                break
            log(f"[DECISION] {prefix}--- Starting refinement of param_idx={param_idx} ({param_name}), "
                f"starting value={cur_params[param_idx]}, bounds={bounds[param_idx]} ---")
            iter = 0
            best_loss = np.inf
            best_value = cur_params[param_idx]
            step_idx = 0
            no_improve_count = 0
            done = False  # per-parameter early exit (early_stop / max_iterations)
            while step_idx < len(steps):
                step = steps[step_idx]
                if param_is_int and not float(step).is_integer():
                    log(f"[DECISION] {prefix}{param_name}: step size {step} is not a whole number and "
                        f"{param_name} is an integer parameter, skipping to next step size.")
                    step_idx += 1
                    continue
                if bounds[param_idx][1] < step - bounds[param_idx][0]:
                    log(f"[DECISION] {prefix}{param_name}: step size {step} too large for bounds "
                        f"{bounds[param_idx]}, skipping to next step size.")
                    step_idx += 1
                    continue
                raw_candidates = [best_value - step, best_value, best_value + step]
                candidates = [
                    max(bounds[param_idx][0], min(bounds[param_idx][1], v))
                    for v in raw_candidates
                ]
                if candidates != raw_candidates:
                    log(f"[DECISION] {prefix}{param_name}: raw candidates {raw_candidates} clamped to "
                        f"bounds {bounds[param_idx]} -> {candidates}")
                candidates = sorted(set(candidates))  # Remove duplicates
                # Evaluate the unchanged current value first. best_loss starts at
                # np.inf, so whichever candidate is scored first is unconditionally
                # accepted as the round's baseline -- if that happened to be an
                # offset candidate and a timeout/early_stop fired right after, this
                # parameter could commit to a value never compared against where it
                # started. Scoring the no-op candidate first guarantees best_value
                # never ends up worse than cur_params[param_idx] going in.
                if best_value in candidates:
                    candidates.remove(best_value)
                    candidates.insert(0, best_value)
                log(f"[DECISION] {prefix}{param_name}: step={step} (step_idx={step_idx}), "
                    f"trying candidates={candidates} around best_value={best_value} "
                    f"(best_loss so far={best_loss:.6f})")
                improved = False
                for v in candidates:
                    test_params = cur_params.copy()
                    test_params[param_idx] = v
                    full_params = dict(zip(param_names, test_params))
                    if tuple(test_params) in history:
                        loss = history[tuple(test_params)]
                        log(f"[DECISION] {prefix}{param_name}={v}: candidate full_params={full_params} "
                            f"-> loss={loss:.6f} (from history cache)")
                    else:
                        loss, result = evaluate_candidate(test_params, use_timeout=True)
                        history[tuple(test_params)] = loss
                        all_results.extend(result)
                        log(f"[DECISION] {prefix}{param_name}={v}: candidate full_params={full_params} "
                            f"-> evaluated loss={loss:.6f}")
                    if timeout_seconds > 0 and time.time() - start_time >= timeout_seconds:
                        timed_out = True
                        if stop_reason is None:
                            stop_reason = "timeout"
                        log(f"[DECISION] {prefix}{param_name}: TIMEOUT reached "
                            f"({time.time() - start_time:.1f}s >= {timeout_seconds:.1f}s) "
                            f"while evaluating {v}. Stopping entire search.")
                        if loss < best_loss:
                            log(f"[DECISION] {prefix}{param_name}={v}: accepted despite timeout "
                                f"(loss {loss:.6f} < best {best_loss:.6f})")
                            best_loss = loss
                            best_value = v
                        break
                    if loss < best_loss:
                        delta = best_loss - loss
                        if delta < early_stop:
                            done = True
                            if stop_reason is None:
                                stop_reason = "early_stop"
                            log(f"[DECISION] {prefix}{param_name}={v}: improvement {delta:.6f} < "
                                f"early_stop threshold {early_stop} -- flagging early stop "
                                f"for this parameter (still accepting the improved value).")
                        log(f"[DECISION] {prefix}{param_name}: UPDATING best_value {best_value} -> {v} "
                            f"(loss improved {best_loss:.6f} -> {loss:.6f})")
                        best_loss = loss
                        best_value = v
                        improved = True
                    else:
                        log(f"[DECISION] {prefix}{param_name}={v}: REJECTED, loss {loss:.6f} "
                            f">= best_loss {best_loss:.6f}, keeping best_value={best_value}")
                if improved:
                    log(f"[DECISION] {prefix}{param_name}: at least one candidate improved this round "
                        f"-> resetting step_idx to 0 (will retry step={steps[0]})")
                    step_idx = 0  # Reset step size if improved
                else:
                    log(f"[DECISION] {prefix}{param_name}: no candidate improved at step={step} "
                        f"-> shrinking to next step size (step_idx {step_idx} -> {step_idx + 1})")
                    step_idx += 1  # Reduce step size if no improvement
                iter += 1
                total_iterations += 1
                if iter >= max_iterations:
                    done = True
                    if stop_reason is None:
                        stop_reason = "max_iterations"
                    log(f"[DECISION] {prefix}{param_name}: reached max_iterations ({iter} >= "
                        f"{max_iterations}) -- stopping refinement of this parameter.")
                if done or timed_out:
                    log(f"[DECISION] {prefix}{param_name}: leaving step-size loop "
                        f"(done={done}, timed_out={timed_out}, stop_reason={stop_reason})")
                    break
            cur_params[param_idx] = best_value
            log(f"[DECISION] {prefix}--- Finished param_idx={param_idx} ({param_name}): "
                f"settled on value={best_value}, loss={best_loss:.6f} ---")

        run_best_params = cur_params.copy()
        # --- Final refinement: grid search with last three step sizes ---
        final_steps = steps[-2:-1]  # last two step sizes
        run_best_loss, result = evaluate_candidate(run_best_params, use_timeout=True)
        all_results.extend(result)
        improved = False
        # Make sure the coordinate-descent end point is itself in `history`,
        # regardless of whether the main loop already put it there, so the scan
        # below always considers it.
        if run_best_params:
            history[tuple(run_best_params)] = run_best_loss

        # log("\n>_ Refining best parameters with small grid search.")
        # if refine_params != 0:
        #     for step in final_steps:
        #         from itertools import product
        #         refine_indices = param_order[:refine_params] if refine_params > 0 else param_order
        #         param_ranges = []
        #         for i in range(len(best_params)):
        #             if i in refine_indices:
        #                 vals = [
        #                     max(bounds[i][0], min(bounds[i][1], best_params[i] + delta))
        #                     for delta in [-step, 0, step]
        #                 ]
        #                 param_ranges.append(sorted(set(vals)))
        #             else:
        #                 # Only keep the current value for non-refined params
        #                 param_ranges.append([best_params[i]])
        #         # log(f" Refinement grid for step {step}: {param_ranges}")
        #         for candidate in product(*param_ranges):
        #             candidate = list(candidate)
        #             if tuple(candidate) in history:
        #                 loss = history[tuple(candidate)]
        #             else:
        #                 loss, result = evaluate_candidate(candidate, use_timeout=False)
        #                 history[tuple(candidate)] = loss
        #                 all_results.extend(result)
        #             if loss < best_loss:
        #                 # print(f"    Improved: {candidate} Loss: {loss:.6f}")
        #                 best_loss = loss
        #                 best_params = candidate
        #                 improved = True
        # log(f"\nBest parameters after refinement: {best_params}, Loss: {best_loss:.6f}")

        return run_best_params, run_best_loss

    if multi_start:
        # Screen a set of stratified candidate initial values with a single
        # (full-fidelity) evaluation each -- much cheaper than a full
        # coordinate search per candidate -- then only run the expensive
        # full search from the best few. The resolved default/override
        # initial value is always included so multi_start can never do
        # worse than the single-start path would have from that same seed.
        seeds = _stratified_candidate_params(
            method, max(0, multi_start_n_candidates - 1), seed=multi_start_seed
        )
        seeds.append(initial_params)
        log(f"[MULTI-START] {method}: screening {len(seeds)} candidate initial values "
            f"(top {multi_start_top_k} will be refined with the full coordinate search, "
            f"seed={multi_start_seed if multi_start_seed is not None else 'random'}).")
        screened = []
        for i, seed in enumerate(seeds):
            if timed_out:
                log(f"[MULTI-START] {method}: search already timed out, stopping screening "
                    f"after {len(screened)}/{len(seeds)} candidates.")
                break
            key = tuple(seed)
            if key in history:
                loss = history[key]
                log(f"[MULTI-START] candidate {i}: {seed} -> loss={loss:.6f} (from history cache)")
            else:
                log(f"[MULTI-START] candidate {i}: {seed} -> evaluating...")
                loss, result = evaluate_candidate(seed, use_timeout=True)
                history[key] = loss
                all_results.extend(result)
                log(f"[MULTI-START] candidate {i}: {seed} -> loss={loss:.6f}")
                if timeout_seconds > 0 and time.time() - start_time >= timeout_seconds:
                    timed_out = True
                    if stop_reason is None:
                        stop_reason = "timeout"
                    log(f"[MULTI-START] {method}: TIMEOUT reached while screening candidate {i}.")
            screened.append((loss, seed))

        screened.sort(key=lambda item: item[0])
        top_seeds = []
        seen_seeds = set()
        for loss, seed in screened:
            key = tuple(seed)
            if key in seen_seeds:
                continue
            seen_seeds.add(key)
            top_seeds.append(seed)
            if len(top_seeds) >= multi_start_top_k:
                break
        if not top_seeds:
            top_seeds = [initial_params]
        log(f"[MULTI-START] {method}: refining top {len(top_seeds)} of {len(screened)} "
            f"screened candidate(s): {top_seeds}")

        best_params, best_loss = None, np.inf
        for i, seed in enumerate(top_seeds):
            if timed_out and best_params is not None:
                log(f"[MULTI-START] {method}: search timed out, skipping remaining "
                    f"{len(top_seeds) - i} seed(s).")
                break
            params_i, loss_i = run_coordinate_search(
                seed, label=f"seed {i + 1}/{len(top_seeds)}"
            )
            log(f"[MULTI-START] seed {i + 1}/{len(top_seeds)} finished: "
                f"params={params_i}, loss={loss_i:.6f}")
            # `best_params is None` keeps the first seed's result even when
            # every loss is NaN (NaN < inf is False): the single-start path
            # always returns its walk's end point, so multi_start must too
            # rather than falling through to the None that would crash the
            # best_params dict comprehension below.
            if best_params is None or loss_i < best_loss:
                best_params, best_loss = params_i, loss_i
    else:
        best_params, best_loss = run_coordinate_search(initial_params)

    if stop_reason is None:
        # Every run exhausted every step size without any early-exit
        # condition firing, i.e. the search converged on its own.
        stop_reason = "steps_exhausted"
    log(f"[DECISION] All parameters refined. Overall stop_reason={stop_reason}, "
        f"total_iterations={total_iterations}, distinct evaluations={len(history)}, "
        f"best_params={best_params}")

    # --- Take the best combination seen anywhere during the search ---
    # Coordinate descent only ever varies one parameter at a time relative to
    # whatever the other parameters happened to be set to when their turn in
    # param_order came up, so the walk's sequential end point is not
    # guaranteed to be the best combination this run actually evaluated -- an
    # earlier candidate (including the initial seed, always the very first
    # thing scored -- see the "evaluate the unchanged value first" comment
    # above) can score lower than where the walk ends up, e.g. because a
    # later parameter's refinement made an earlier one's choice stale, or a
    # timeout/early_stop cut a parameter short. `history` has the loss for
    # every distinct combination this run evaluated, so scan it here and keep
    # whichever is best instead of trusting the walk blindly.
    if history:
        history_best_values, history_best_loss = min(
            history.items(), key=lambda item: item[1]
        )
        if history_best_loss < best_loss:
            log(
                f"[DECISION] {method}: history has a better combination than the "
                f"coordinate-descent end point -- SWITCHING to {list(history_best_values)} "
                f"(loss {history_best_loss:.6f}) instead of {best_params} (loss {best_loss:.6f})"
            )
            best_params = list(history_best_values)
            best_loss = history_best_loss
        else:
            log(
                f"[DECISION] {method}: coordinate-descent end point {best_params} "
                f"(loss {best_loss:.6f}) is already the best of {len(history)} "
                f"evaluated combinations -- keeping it."
            )

    params_keys = list(method_params[method].keys())
    best_params = {params_keys[i]: best_params[i] for i in range(len(best_params))}
    log(f"[DECISION] === {method} search finished: best_params={best_params}, "
        f"best_loss={best_loss:.6f}, stop_reason={stop_reason}, "
        f"total_iterations={total_iterations}, distinct evaluations={len(history)} ===")
    results = {
        "method": method,
        "best_params": best_params,
        "best_loss": best_loss,
        "all_results": all_results,
        "raw_metrics_cache_updates": cache_updates,
        "n_iterations": total_iterations,
        # history holds one entry per distinct parameter set scored, so its
        # length is the number of objective-function evaluations (repeats of an
        # already-seen parameter set are served from history, not re-evaluated).
        "n_evaluations": len(history),
        "stopping_criteria": stop_reason,
    }
    return results


import time
import signal


class TimeoutException(Exception):
    pass


def handler(signum, frame):
    raise TimeoutException()


RAW_METRIC_KEYS = (
    "MSE",
    "Share_Neg_Synthetic",
    "Share_Non_Baseline",
    "Share_Neg_Connected",
    "Smoothness",
)


def process_file_with_timeout(values, timeout=None, **kwargs):
    if timeout is None:
        timeout = kwargs.get("timeout", 60 * 5)  # 5 minutes
    timeout = int(timeout)
    signal.signal(signal.SIGALRM, handler)
    signal.alarm(timeout)
    try:
        loss, result = process_file(values, **kwargs)
        signal.alarm(0)  # Disable alarm
        return loss, result
    except TimeoutException:
        log("Processing has timed out!")
        return 1000, []


def process_file(values=None, **kwargs):
    integers = kwargs.get("integers", True)
    method = kwargs.get("method", "White-top-hats")

    if integers:
        # Coerce per parameter, not with a blanket int() over the whole
        # vector. The integer-typed parameters (win_size_x, cycles, fwhm,
        # ...) get fed into range()/np.zeros() sizing downstream and raise
        # TypeError on a float, but the float-typed ones must keep their
        # fractional part. Circularly-symmetric's `smooth` is the clear
        # case: it is a continuous UnivariateSpline smoothing factor
        # (replicate_bgcsym2 uses it as s=smooth*len(bin_centers)) whose
        # default is 0.1, so a blanket int() collapsed every fractional
        # value to 0 -- the 0.1 optimization step became a no-op that
        # scored a dozen distinct `smooth` values against the identical
        # smooth=0 background, and the winning loss was measured at a
        # different `smooth` than QuadrantFolder.applyBackgroundSubtraction
        # (which does not cast) then applied.
        #
        # `isinstance(default, int)` is the same type test
        # _resolve_initial_params and _stratified_candidate_params use, so
        # all three agree on which parameters are integral.
        values = [
            int(v) if isinstance(d, int) else float(v)
            for d, v in zip(method_params[method].values(), values)
        ]
    else:
        values = [float(x) for x in values]

    result = []
    params = _build_method_params(method, values)

    kwargs_bg = {
        "method": kwargs.get("method", "White-top-hats"),
        "tmp_avg_fold": kwargs["tmp_avg_fold"],
        "avg_fold": kwargs["avg_fold"],
        "tmp_rmin": kwargs["tmp_rmin"],
        "rmin": kwargs["rmin"],
        "tmp_center": kwargs["tmp_center"],
        "params": params,
        "downsample_factor": kwargs["downsample_factor"],
        "mask": kwargs.get("mask", None),
    }

    dimg_fold = applyBackgroundRemoval(**kwargs_bg)

    kwargs_bg["tmp_avg_fold"] = kwargs["tmp_avg_fold_with_syn"]
    kwargs_bg["avg_fold"] = kwargs["avg_fold_with_syn"]
    dimg_fold_syn = applyBackgroundRemoval(**kwargs_bg)

    dimg = makeFullImage(dimg_fold)
    orig_img = kwargs["orig_img"]

    dbg = orig_img - dimg
    baseline = kwargs.get("evaluation_baseline", None)
    if baseline is not None:
        baseline = max(qf_defaults.MIN_EVAL_BASELINE, float(baseline))
    syn_srt = kwargs.get("synthetic_data", None)
    syn_mask = kwargs.get("synthetic_mask", None)
    gen_mask = kwargs.get("mask", None)
    syn_img, syn_srt, syn_mask, gen_mask_fold = prepare_synthetic_eval_pair(
        dimg_fold_syn, dimg_fold, syn_srt, syn_mask, gen_mask
    )

    raw_eval = full_eval_metrics(
        dimg,
        dbg,
        syn_img=syn_img,
        syn_str=syn_srt,
        syn_mask=syn_mask,
        gen_mask=gen_mask,
        gen_mask_fold=gen_mask_fold,
        baseline_value=baseline,
        normalize_metrics=False,
        mean_metric_values=kwargs.get("mean_metric_values", None),
        metric_weights=kwargs.get("metric_weights", None),
    )

    raw_metrics = {key: raw_eval.get(key, 0.0) for key in RAW_METRIC_KEYS}
    loss = compute_loss_from_raw(
        raw_metrics,
        mean_metric_values=kwargs.get("mean_metric_values", None),
        metric_weights=kwargs.get("metric_weights", None),
    )
    cache_key = _build_raw_metrics_cache_key(method, values, params, kwargs)
    metrics = _build_result_record(
        method=method,
        params=params,
        raw_metrics=raw_metrics,
        loss=loss,
        cache_key=cache_key,
        from_cache=False,
        mean_metric_values=kwargs.get("mean_metric_values", None),
    )
    result.append(metrics)

    return loss, result
