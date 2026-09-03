method_bounds = {
    "None": {},
    "Average": {},
    "2D Convexhull": {
        "degree": [0.5, 2],  # degree of polynomial fit
    },
    "Circularly-symmetric": {
        "smooth": [0.1, 50],  # any positive number (larger numbers means more smoothing)
        "tension": [1, 5],
        "radial_bin": [2, 200],  # in pixels
        "cirmin": [0, 5],  # in pixels
        "cirmax": [5, 50],  # in pixels
    },
    "White-top-hats": {
        "tophat": [1, 200],
    },
    "Roving Window": {
        "tension": [1, 5],  # must be 1 <= t <= 5 (3 is a cubic spline)
        "win_size_x": [5, 100],  # in pixels
        "win_size_y": [5, 100],  # in pixels
        "win_sep_x": [2, 50],  # in pixels
        "win_sep_y": [2, 50],  # in pixels
        "smooth": [0, 0],
        "cirmin": [0, 5],
        "cirmax": [5, 50],  # in %
    },
    "Smoothed-Gaussian": {
        "fwhm": [2, 150],  # in pixels
        "cycles": [2, 2000],
    },
    "Smoothed-BoxCar": {
        "boxcar_x": [2, 150],
        "boxcar_y": [2, 150],
        "cycles": [5, 2000],
    },
}

method_order = {
    "None": [],
    "Average": [],
    "2D Convexhull": [0],
    # "Circularly-symmetric": [2,4,3,0,1, 2,4],
    "Circularly-symmetric": [0, 2, 4, 3, 0, 1, 2, 4],
    "White-top-hats": [0],
    "Roving Window": [1, 2, 3, 4, 7, 5, 0, 6, 1, 2, 3, 4, 7, 5],
    "Smoothed-Gaussian": [0, 1, 0, 1],
    "Smoothed-BoxCar": [2, 0, 1, 2, 0, 1],
}


method_params = {
    "None": {},
    "Average": {},
    "2D Convexhull": {
        "degree": 1,
    },
    "Circularly-symmetric": {
        "smooth": 0.1,  # [0.1, 200] any positive number (larger numbers means more smoothing)
        "tension": 1,  # NOT used. set as 1.
        "radial_bin": 10,  # in pixels # 2-500
        "cirmin": 0,  # in pixels 0-24
        "cirmax": 25,  # in pixels 25-50
    },
    "White-top-hats": {
        "tophat": 50,
    },
    # multiple parameters
    "Roving Window": {
        "tension": 1,  # must be 1 <= t <= 5 (3 is a cubic spline)
        "win_size_x": 15,  # in pixels
        "win_size_y": 15,  # in pixels
        "win_sep_x": 10,  # in pixels
        "win_sep_y": 10,  # in pixels
        "smooth": 0,
        "cirmin": 0,
        "cirmax": 25,  # in %
    },
    "Smoothed-Gaussian": {
        "fwhm": 15,  # in pixels
        "cycles": 250,
    },
    "Smoothed-BoxCar": {
        "boxcar_x": 15,
        "boxcar_y": 15,
        "cycles": 250,
    },
}
