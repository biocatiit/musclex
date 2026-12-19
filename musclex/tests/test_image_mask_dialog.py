import os
from unittest.mock import Mock

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import numpy as np
import pytest
from PySide6.QtWidgets import QApplication

from musclex.ui.ImageMaskDialog import ImageMaskDialog


@pytest.fixture(scope="module")
def qapp():
    return QApplication.instance() or QApplication([])


def test_first_draw_mask_shows_current_threshold_overlay(qapp, tmp_path, monkeypatch):
    image = np.arange(100, dtype=np.float32).reshape(10, 10)
    dialog = ImageMaskDialog(image, tmp_path, float(image.min()), float(image.max()))

    dialog.show()
    qapp.processEvents()
    dialog.maskLowThreshChkbx.setChecked(True)
    dialog.maskLowThresh.setValue(20)
    dialog.maskHighThreshChkbx.setChecked(True)
    dialog.maskHighThresh.setValue(70)

    canvas_draw = Mock(wraps=dialog.maskTool.viewer.canvas.draw)
    monkeypatch.setattr(dialog.maskTool.viewer.canvas, "draw", canvas_draw)

    dialog.drawMask()

    assert dialog.maskTool.isVisible()
    assert np.array_equal(
        dialog.maskTool.low_threshold_mask,
        image > dialog.maskLowThresh.value(),
    )
    assert np.array_equal(
        dialog.maskTool.high_threshold_mask,
        image < dialog.maskHighThresh.value(),
    )
    canvas_draw.assert_called_once()
    dialog.close()
