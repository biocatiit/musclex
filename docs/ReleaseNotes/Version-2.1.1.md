# Version-2.1.1

Release Date: August 2026

Version 2.1.1 adds NeXus/HDF5 support to the X-Ray Viewer, improves image
selection and interaction workflows, and includes focused fixes for Projection
Traces and package publishing.

---

## New Features

### X-Ray Viewer – NeXus and HDF5 Support

- Added support for opening NeXus `.nxs` files and HDF5 datasets in the X-Ray
  Viewer.
- Added a single-instance protocol for delivering NeXus and HDF5 dataset
  requests to an existing X-Ray Viewer process.
- Updated file selection and image navigation to recognize and open supported
  NeXus/HDF5 image references.
- Improved dataset resolution and validation for HDF5 image references.

### Quadrant Folding

- Batch image selection now preserves the currently selected image when
  switching to a selected batch of folders.
- Quadrant selections can be ignored or restored directly from the right-click
  menu.
- Updated Y-axis handling to preserve the visible image orientation during
  zoom and result rendering.

### Projection Traces

- Refined mirrored peak selection and fitting behavior.
- Added peak visibility checks so off-range mirrored peaks are not displayed as
  invalid annotations.
- Improved peak annotation layout and local-coordinate handling for horizontal
  and oriented boxes.

---

## Improvements

### File and Dataset Handling

- Improved NeXus file discovery, HDF5 dataset selection, and image-loading
  validation in `FileManager`.
- Preserved inverted Y-axis orientation in DoubleZoom views.
- Improved handling of HDF5 datasets containing a single image or an explicitly
  selected dataset.

### Processing and Cache Behavior

- Applied the current Projection Traces box configuration consistently instead
  of retaining stale per-image processing results.
- Preserved selected images and physical source identities when rebuilding
  Quadrant Folding batch selections.
- Improved right-click quadrant handling to avoid stale ignore/unignore state.

### Release and Publishing

- Added and refined GitHub Actions workflows for coordinated PyPI and Conda
  package publishing.
- Updated release documentation with package selection and publishing inputs.

---

## Bug Fixes

- Fixed stale Projection Traces processing results when peak or box
  configuration changed.
- Fixed annotation layout issues caused by mirrored peaks outside a projection
  box.
- Fixed incorrect local peak distance handling for some oriented and vertical
  box selections.
- Fixed Y-axis behavior in Quadrant Folding and DoubleZoom result views.
- Fixed batch image selection so the active image may remain selected across
  folder changes.
- Corrected test-summary values for Projection Traces Box M3 and Box M6 metrics.

---

## Documentation and Testing

- Updated the X-Ray Viewer documentation for NeXus/HDF5 workflows.
- Added regression coverage for NeXus and HDF5 file support, single-instance
  viewer requests, and dataset selection.
- Added tests for DoubleZoom Y-axis orientation.
- Added tests for Quadrant Folding batch selection and ignore/unignore behavior.
- Added tests for mirrored peak selection, peak visibility, and Projection
  Traces fitting edge cases.

```{note}
MuscleX 2.1.1 release packages are built with Python 3.10.
```
