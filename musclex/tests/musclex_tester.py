"""
Copyright 1999 Illinois Institute of Technology

Permission is hereby granted, free of charge, to any person obtaining
a copy of this software and associated documentation files (the
"Software"), to deal in the Software without restriction, including
without limitation the rights to use, copy, modify, merge, publish,
distribute, sublicense, and/or sell copies of the Software, and to
permit persons to whom the Software is furnished to do so, subject to
the following conditions:

The above copyright notice and this permission notice shall be
included in all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
IN NO EVENT SHALL ILLINOIS INSTITUTE OF TECHNOLOGY BE LIABLE FOR ANY
CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

Except as contained in this notice, the name of Illinois Institute
of Technology shall not be used in advertising or otherwise to promote
the sale, use or other dealings in this Software without prior written
authorization from Illinois Institute of Technology.
"""

import os
import sys
import json
import unittest

# import subprocess
import shutil
import pandas as pd
import numpy as np
from time import gmtime, strftime
from math import floor, log10
from musclex import __version__
from musclex.tests.csv_comparison import numeric_values_match

try:
    from ..headless.EQStartWindowh import EQStartWindowh
    from ..headless.QuadrantFoldingh import QuadrantFoldingh
    from ..headless.DIImageWindowh import DIImageWindowh
    from ..headless.ProjectionTracesh import ProjectionTracesh
    from ..headless.AddIntensitiesExph import AddIntensitiesExph
except:  # for coverage
    from headless.EQStartWindowh import EQStartWindowh
    from headless.QuadrantFoldingh import QuadrantFoldingh
    from headless.DIImageWindowh import DIImageWindowh
    from headless.ProjectionTracesh import ProjectionTracesh
    from headless.AddIntensitiesExph import AddIntensitiesExph

N = 4  # number of significant digits
ignore_columns = []  # Columns to ignore, 1-based index
sort_key = 1  # Column to sort by, 1-based index
rtol = 1e-03
atol = 1e-06


class MuscleXGlobalTester(unittest.TestCase):
    """
    Unittest class testing musclex through headless version and comparing it to saved results created with GUI
    """

    @classmethod
    def setUpClass(cls):
        if getattr(sys, "frozen", False):
            cls.currdir = sys._MEIPASS
            cls.run_cmd = "./musclex-main"
        else:
            cls.currdir = os.path.dirname(__file__)
            cls.run_cmd = "musclex"
        cls.inpath = os.path.join(cls.currdir, "test_images")
        cls.testversion = __version__  # change this to test against a different version
        cls.input_types = [
            ".adsc",
            ".cbf",
            ".edf",
            ".fit2d",
            ".mar345",
            ".marccd",
            ".pilatus",
            ".tif",
            ".hdf5",
            ".smv",
        ]
        cls.logname = os.path.join(cls.currdir, "test_logs", "test.log")
        if not os.path.isdir(os.path.dirname(cls.logname)):
            os.mkdir(os.path.dirname(cls.logname))
        if os.path.exists(cls.logname):
            append_write = "a"
        else:
            append_write = "w"

        with open(cls.logname, append_write) as lf:
            lf.write("\n{}\n".format("-" * 80))
            lf.write(
                "Beginning test at {}\n".format(strftime("%Y-%m-%d %H:%M:%S", gmtime()))
            )
            lf.write(f"Testing MuscleX version: {__version__}\n")
            lf.write("\nSummary of Test Results\n")

    @classmethod
    def tearDownClass(cls):
        with open(cls.logname, "a") as lf:
            lf.write(
                "Ending test at {}\n".format(strftime("%Y-%m-%d %H:%M:%S", gmtime()))
            )
            lf.write(f'\n{"-"*80}\n')

    ####### EQUATOR TEST #######
    def testHeadlessMarEquator(self):
        mar_dir = os.path.join(self.currdir, "testImages", "MARimages")
        for filename in os.listdir(mar_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(mar_dir, filename)
                EQStartWindowh(f, True, True, os.path.join(mar_dir, "eqsettings.json"))
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "eq", "-h", "-i", f, "-s", os.path.join(mar_dir, "eqsettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless Equator is equivalent to GUI Equator\033[0;3140m"
        )
        generated_results = os.path.join(mar_dir, "eq_results", "summary2.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "MARimages", "eq_results", "summary2.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(3) # Rounds up to 3 decimals to avoid computer errors
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(3)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting Equator on {mar_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(f"Testing Equator on {mar_dir} ..... \033[0;32mPASSED\033[0;3140m")
        self.log_results(pass_test, "Equator MAR Image")
        self._compareToGuiBaselineIfPresent(
            mar_dir,
            os.path.join(mar_dir, "eq_results", "summary.csv"),
            "Equator MAR",
            gui_subdir="eq_results_gui",
            gui_filename="summary.csv",
            ignore_cols=(),
        )
        self.assertTrue(pass_test, "Equator Image Headless Test for MAR image failed.")

        # Remove cache folders
        if os.path.exists(os.path.join(mar_dir, "eq_cache")):
            shutil.rmtree(os.path.join(mar_dir, "eq_cache"))

    def testHeadlessEigerEquator(self):
        eiger_dir = os.path.join(self.currdir, "testImages", "EIGERimages")
        for filename in os.listdir(eiger_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(eiger_dir, filename)
                EQStartWindowh(
                    f, True, True, os.path.join(eiger_dir, "eqsettings.json")
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "eq", "-h", "-i", f, "-s", os.path.join(eiger_dir, "eqsettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless Equator is equivalent to GUI Equator\033[0;3140m"
        )
        generated_results = os.path.join(eiger_dir, "eq_results", "summary2.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "EIGERimages", "eq_results", "summary2.csv"
        )
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(1)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(1)
        # res = pd.merge(file1, file2)

        # if len(res.index) != len(file1.index):
        #     pass_test = False
        if not pass_test:
            print(
                f"\nTesting Equator on {eiger_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(f"Testing Equator on {eiger_dir} ..... \033[0;32mPASSED\033[0;3140m")
        self.log_results(pass_test, "Equator EIGER Image")
        self._compareToGuiBaselineIfPresent(
            eiger_dir,
            os.path.join(eiger_dir, "eq_results", "summary.csv"),
            "Equator EIGER",
            gui_subdir="eq_results_gui",
            gui_filename="summary.csv",
            ignore_cols=(),
            column_atol_overrides={"Fitting error": 2e-4},
        )
        self.assertTrue(
            pass_test, "Equator Image Headless Test for EIGER image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(eiger_dir, "eq_cache")):
            shutil.rmtree(os.path.join(eiger_dir, "eq_cache"))

    def testHeadlessPilatusEquator(self):
        pilatus_dir = os.path.join(self.currdir, "testImages", "PILATUSimages")
        for filename in os.listdir(pilatus_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(pilatus_dir, filename)
                EQStartWindowh(
                    f, True, True, os.path.join(pilatus_dir, "eqsettings.json")
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "eq", "-h", "-i", f, "-s", os.path.join(pilatus_dir, "eqsettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless Equator is equivalent to GUI Equator\033[0;3140m"
        )
        generated_results = os.path.join(pilatus_dir, "eq_results", "summary2.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "PILATUSimages", "eq_results", "summary2.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(2)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(1)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting Equator on {pilatus_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing Equator on {pilatus_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "Equator PILATUS Image")
        self._compareToGuiBaselineIfPresent(
            pilatus_dir,
            os.path.join(pilatus_dir, "eq_results", "summary.csv"),
            "Equator PILATUS",
            gui_subdir="eq_results_gui",
            gui_filename="summary.csv",
            ignore_cols=(),
        )
        self.assertTrue(
            pass_test, "Equator Image Headless Test for PILATUS image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(pilatus_dir, "eq_cache")):
            shutil.rmtree(os.path.join(pilatus_dir, "eq_cache"))

    ####### QUADRANT FOLDER TEST #######
    def _compareToGuiBaselineIfPresent(
        self,
        dataset_dir,
        generated_results,
        label,
        gui_subdir="qf_results_gui",
        gui_filename="summary.csv",
        ignore_cols=(9,),
        rtol_override=None,
        atol_override=None,
        column_atol_overrides=None,
    ):
        """
        Optional secondary check: if <dataset_dir>/<gui_subdir>/<gui_filename>
        exists, compare the freshly-generated headless CSV against it.
        That CSV is meant to be dropped in by the user after a manual
        GUI run; this lets us catch headless<->GUI drift without
        committing the GUI CSV as the authoritative baseline.

        - No-op (silent) when the GUI CSV is absent.
        - assertTrue-fails when present but mismatched, so the regression
          surfaces in the unittest report. Failure here is independent of
          the upstream <module>_results/summary.csv baseline comparison.

        ``gui_subdir`` / ``gui_filename`` / ``ignore_cols`` allow per-module
        overrides:
          - QF uses qf_results_gui/summary.csv with ignore_columns=[9]
            (the parameters column, which serializes a dict and can
            differ in dict ordering across runs).
          - EQ uses eq_results_gui/summary.csv with no ignored columns.
            EIGER's ``Fitting error`` additionally allows a 2e-4 absolute
            difference, or the normal relative tolerance, whichever is larger.
          - PT uses pt_results_gui/summary.csv with no ignored columns
            and a wider rtol to mirror the upstream PT baseline check.

        ``rtol_override`` / ``atol_override`` let each test pin the same
        tolerance the module's primary baseline uses. Defaults to the
        module-level ``rtol`` / ``atol`` when omitted.
        """
        gui_results = os.path.join(dataset_dir, gui_subdir, gui_filename)
        if not os.path.exists(gui_results):
            return

        effective_rtol = rtol if rtol_override is None else rtol_override
        effective_atol = atol if atol_override is None else atol_override

        print(
            f"\033[3;33m\nVerifying that headless {label} matches GUI summary at "
            f"{gui_results}\033[0;3140m"
        )
        pass_test = compare_csv_files(
            generated_results,
            gui_results,
            ignore_columns=list(ignore_cols),
            sort_key=sort_key,
            rtol=effective_rtol,
            atol=effective_atol,
            column_atol_overrides=column_atol_overrides,
        )
        if pass_test:
            print(
                f"Testing {label} headless-vs-GUI on {dataset_dir} ..... "
                f"\033[0;32mPASSED\033[0;3140m"
            )
        else:
            print(
                f"\nTesting {label} headless-vs-GUI on {dataset_dir} ..... "
                f"\033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nGUI reference file: {p2}\n".format(
                    p1=generated_results, p2=gui_results
                )
            )
        self.log_results(pass_test, f"{label} headless-vs-GUI")
        self.assertTrue(
            pass_test,
            f"{label} headless summary does not match GUI summary at {gui_results}.",
        )

    def _report_divergent_background_metrics(self, dataset_dir, baseline_dir, label):
        """
        Diagnostic printed when a QF summary.csv comparison fails (typically a
        ``loss`` mismatch): diff the per-image ``background_metrics.csv``
        (freshly generated vs committed baseline) column-by-column and print
        exactly which metrics diverged. This localizes a loss change to
        specific metrics -- e.g. a synthetic-only shift (MSE /
        Share_Neg_Synthetic) vs a mask metric (Share_Non_Baseline /
        Smoothness) -- without a manual rerun.

        Requires ``save_metrics_to_csv: true`` in the dataset's
        qfsettings.json (so the generated file exists) and a committed
        baseline ``background_metrics.csv`` under
        ``<baseline_dir>/qf_results/bg/``. No-ops with a printed note when
        either file is absent, so it never masks the underlying summary
        failure.
        """
        gen = os.path.join(dataset_dir, "qf_results", "bg", "background_metrics.csv")
        base = os.path.join(baseline_dir, "qf_results", "bg", "background_metrics.csv")
        if not os.path.exists(gen):
            print(
                f"[background_metrics] {label}: no generated file at {gen} "
                f"(set save_metrics_to_csv=true in qfsettings.json to enable "
                f"this diagnostic)."
            )
            return
        if not os.path.exists(base):
            print(
                f"[background_metrics] {label}: no baseline file at {base} "
                f"(commit a baseline background_metrics.csv to enable metric "
                f"diffing)."
            )
            return

        dg = pd.read_csv(gen)
        db = pd.read_csv(base)
        if "ImageName" not in dg.columns or "ImageName" not in db.columns:
            print(
                f"[background_metrics] {label}: no ImageName column to align "
                f"on; skipping metric diff."
            )
            return
        dg = dg.set_index("ImageName")
        db = db.set_index("ImageName")

        # Non-metric / non-numeric columns carry no signal for a loss diff.
        ignore_cols = {"Method", "BgParameters"}
        numeric_cols = [
            c
            for c in dg.columns
            if c in db.columns
            and c not in ignore_cols
            and pd.api.types.is_numeric_dtype(dg[c])
            and pd.api.types.is_numeric_dtype(db[c])
        ]

        print(
            f"\033[3;33m[background_metrics] {label}: diffing per-image metrics "
            f"(generated vs baseline)\033[0;3140m"
        )
        any_diff = False
        for img in dg.index:
            if img not in db.index:
                any_diff = True
                print(f"  {img}: present in generated but missing from baseline")
                continue
            diffs = []
            for c in numeric_cols:
                gv, bv = dg.loc[img, c], db.loc[img, c]
                gvf = 0.0 if pd.isna(gv) else float(gv)
                bvf = 0.0 if pd.isna(bv) else float(bv)
                if not np.isclose(gvf, bvf, rtol=rtol, atol=atol):
                    diffs.append((c, gvf, bvf))
            if diffs:
                any_diff = True
                print(f"  {img}: {len(diffs)} metric(s) differ")
                for c, gv, bv in diffs:
                    print(
                        f"      {c:34s} generated={gv:.6f}  "
                        f"baseline={bv:.6f}  Δ={gv - bv:+.6f}"
                    )
            else:
                print(f"  {img}: all metrics within tolerance")
        if not any_diff:
            print(
                "  (summary.csv differed but every background metric is within "
                "tolerance -- check the ignored/non-metric columns)"
            )

    def testHeadlessMarQuadrantFolder(self):
        mar_dir = os.path.join(self.currdir, "testImages", "MARimages")
        for filename in os.listdir(mar_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(mar_dir, filename)
                QuadrantFoldingh(
                    f, True, True, os.path.join(mar_dir, "qfsettings.json")
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "qf", "-h", "-i", f, "-s", os.path.join(mar_dir, "qfsettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless QuadrantFolder is equivalent to GUI QuadrantFolder\033[0;3140m"
        )
        generated_results = os.path.join(mar_dir, "qf_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "MARimages", "qf_results", "summary.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(4)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(4)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=[9],
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting QuadrantFolder on {mar_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
            self._report_divergent_background_metrics(
                mar_dir,
                os.path.join(self.currdir, "testResults", "MARimages"),
                "QuadrantFolder MAR",
            )
        else:
            print(
                f"Testing QuadrantFolder on {mar_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "QuadrantFolder MAR Image")
        self._compareToGuiBaselineIfPresent(
            mar_dir, generated_results, "QuadrantFolder MAR"
        )
        self.assertTrue(
            pass_test, "QuadrantFolder Image Headless Test for MAR image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(mar_dir, "qf_cache")):
            shutil.rmtree(os.path.join(mar_dir, "qf_cache"))

    def testHeadlessEigerQuadrantFolder(self):
        eiger_dir = os.path.join(self.currdir, "testImages", "EIGERimages")
        for filename in os.listdir(eiger_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(eiger_dir, filename)
                QuadrantFoldingh(
                    f, True, True, os.path.join(eiger_dir, "qfsettings.json")
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "qf", "-h", "-i", f, "-s", os.path.join(eiger_dir, "qfsettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless QuadrantFolder is equivalent to GUI QuadrantFolder\033[0;3140m"
        )
        generated_results = os.path.join(eiger_dir, "qf_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "EIGERimages", "qf_results", "summary.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(4)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(4)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=[9],
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting QuadrantFolder on {eiger_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
            self._report_divergent_background_metrics(
                eiger_dir,
                os.path.join(self.currdir, "testResults", "EIGERimages"),
                "QuadrantFolder EIGER",
            )
        else:
            print(
                f"Testing QuadrantFolder on {eiger_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "QuadrantFolder EIGER Image")
        self._compareToGuiBaselineIfPresent(
            eiger_dir, generated_results, "QuadrantFolder EIGER"
        )
        self.assertTrue(
            pass_test, "QuadrantFolder Image Headless Test for EIGER image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(eiger_dir, "qf_cache")):
            shutil.rmtree(os.path.join(eiger_dir, "qf_cache"))

    def testHeadlessPilatusQuadrantFolder(self):
        pilatus_dir = os.path.join(self.currdir, "testImages", "PILATUSimages")
        for filename in os.listdir(pilatus_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(pilatus_dir, filename)
                QuadrantFoldingh(
                    f, True, True, os.path.join(pilatus_dir, "qfsettings.json")
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "qf", "-h", "-i", f, "-s", os.path.join(pilatus_dir, "qfsettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless QuadrantFolder is equivalent to GUI QuadrantFolder\033[0;3140m"
        )
        generated_results = os.path.join(pilatus_dir, "qf_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "PILATUSimages", "qf_results", "summary.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(4)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(4)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=[9],
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting QuadrantFolder on {pilatus_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
            self._report_divergent_background_metrics(
                pilatus_dir,
                os.path.join(self.currdir, "testResults", "PILATUSimages"),
                "QuadrantFolder PILATUS",
            )
        else:
            print(
                f"Testing QuadrantFolder on {pilatus_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "QuadrantFolder PILATUS Image")
        self._compareToGuiBaselineIfPresent(
            pilatus_dir, generated_results, "QuadrantFolder PILATUS"
        )
        self.assertTrue(
            pass_test, "QuadrantFolder Image Headless Test for PILATUS image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(pilatus_dir, "qf_cache")):
            shutil.rmtree(os.path.join(pilatus_dir, "qf_cache"))

    ####### QF SETTINGS BINDINGS SCHEMA TEST #######
    def testQFSettingsBindingsSchema(self):
        """
        Every key persisted in a baseline qfsettings.json must be
        classifiable by the GUI load-path binding tables. An 'unknown'
        result means either:
          - getFlags()/saveSettings() added a key without adding a
            corresponding load binding, OR
          - the JSON contains an obsolete key that should be removed
            at the source (so headless and GUI stay in sync).
        Either way, this test fails fast instead of letting Load
        Settings silently drop fields.
        """
        try:
            from ..utils.qf_settings_bindings import classify_qf_setting_key
        except ImportError:  # for coverage / packaging
            from utils.qf_settings_bindings import classify_qf_setting_key

        datasets = ("MARimages", "EIGERimages", "PILATUSimages")
        all_problems = {}
        for ds in datasets:
            path = os.path.join(self.currdir, "testImages", ds, "qfsettings.json")
            if not os.path.isfile(path):
                continue
            with open(path, "r") as f:
                settings = json.load(f)
            unknown = sorted(
                k for k in settings if classify_qf_setting_key(k) == "unknown"
            )
            if unknown:
                all_problems[ds] = unknown

        pass_test = not all_problems
        if pass_test:
            print(
                "\nTesting QF Settings bindings schema ..... "
                "\033[0;32mPASSED\033[0;3140m"
            )
        else:
            print(
                "\nTesting QF Settings bindings schema ..... "
                f"\033[0;31mFAILED\033[0;3140m\nUnknown keys per dataset: "
                f"{all_problems}"
            )
        self.log_results(pass_test, "QF Settings Bindings Schema")
        self.assertTrue(
            pass_test,
            f"qfsettings.json contains keys not handled by loadSettings(): "
            f"{all_problems}",
        )

    ####### EQ SETTINGS BINDINGS SCHEMA TEST #######
    def testEQSettingsBindingsSchema(self):
        """
        Every key persisted in a baseline eqsettings.json must be
        classifiable by EquatorWindow.loadSettings()'s binding tables.
        An 'unknown' result means either:
          - getSettings() / getFittingSettings() added a key without
            adding a corresponding load binding, OR
          - the JSON contains an obsolete key that should be removed
            at the source (so headless and GUI stay in sync).
        Either way, this test fails fast instead of letting Load
        Settings silently drop fields.
        """
        try:
            from ..utils.eq_settings_bindings import classify_eq_setting_key
        except ImportError:  # for coverage / packaging
            from utils.eq_settings_bindings import classify_eq_setting_key

        datasets = ("MARimages", "EIGERimages", "PILATUSimages")
        all_problems = {}
        for ds in datasets:
            path = os.path.join(self.currdir, "testImages", ds, "eqsettings.json")
            if not os.path.isfile(path):
                continue
            with open(path, "r") as f:
                settings = json.load(f)
            unknown = sorted(
                k for k in settings if classify_eq_setting_key(k) == "unknown"
            )
            if unknown:
                all_problems[ds] = unknown

        pass_test = not all_problems
        if pass_test:
            print(
                "\nTesting EQ Settings bindings schema ..... "
                "\033[0;32mPASSED\033[0;3140m"
            )
        else:
            print(
                "\nTesting EQ Settings bindings schema ..... "
                f"\033[0;31mFAILED\033[0;3140m\nUnknown keys per dataset: "
                f"{all_problems}"
            )
        self.log_results(pass_test, "EQ Settings Bindings Schema")
        self.assertTrue(
            pass_test,
            f"eqsettings.json contains keys not handled by loadSettings(): "
            f"{all_problems}",
        )

    def testDeriveProcessingCalibration(self):
        """
        Lock the contract between SettingsManager.derive_processing_calibration()
        and EquatorWindow.getFlags() so headless and GUI stay aligned:

          - No calibration.info OR empty cache -> empty dict. This
            mirrors the GUI state when the user never opened the
            calibration dialog (downstream summary.csv shows ``d10 = -``).
          - ``type == 'img'`` -> ``lambda_sdd = silverB * radius`` (no
            other intermediate copied through).
          - ``type != 'img'`` -> ``lambda_sdd = lambda * sdd / pixel_size``.
          - ``detector`` is passed through whenever present.

        Drift here means GUI ``getFlags`` and headless ``getSettings``
        will compute different lambda_sdd values from the same
        calibration.info, which silently corrupts d10 / fit metrics
        without a noisy failure.
        """
        try:
            from ..utils.settings_manager import SettingsManager
        except ImportError:  # for coverage / packaging
            from utils.settings_manager import SettingsManager

        import tempfile
        import pickle
        import pathlib

        def _make_cache(tmpdir, settings):
            d = pathlib.Path(tmpdir, "settings")
            d.mkdir(parents=True, exist_ok=True)
            with open(d / "calibration.info", "wb") as f:
                pickle.dump({"version": "test", "path": "", "settings": settings}, f)
            return tmpdir

        cases = []

        with tempfile.TemporaryDirectory() as t:
            cases.append(
                (
                    "no settings dir at all",
                    SettingsManager("").derive_processing_calibration(),
                    {},
                )
            )
            cases.append(
                (
                    "missing calibration.info",
                    SettingsManager(t).derive_processing_calibration(),
                    {},
                )
            )

        with tempfile.TemporaryDirectory() as t:
            _make_cache(t, {})
            cases.append(
                (
                    "empty settings dict",
                    SettingsManager(t).derive_processing_calibration(),
                    {},
                )
            )

        with tempfile.TemporaryDirectory() as t:
            _make_cache(
                t,
                {
                    "type": "img",
                    "silverB": 5.838,
                    "radius": 884.0,
                    "detector": "pilatus3_2m",
                },
            )
            cases.append(
                (
                    "img-type with detector",
                    SettingsManager(t).derive_processing_calibration(),
                    {"lambda_sdd": 5.838 * 884.0, "detector": "pilatus3_2m"},
                )
            )

        with tempfile.TemporaryDirectory() as t:
            _make_cache(
                t, {"type": "cont", "lambda": 1.5, "sdd": 200.0, "pixel_size": 0.075}
            )
            cases.append(
                (
                    "cont-type without detector",
                    SettingsManager(t).derive_processing_calibration(),
                    {"lambda_sdd": 1.5 * 200.0 / 0.075},
                )
            )

        with tempfile.TemporaryDirectory() as t:
            _make_cache(t, {"type": "img", "silverB": 1.0})
            cases.append(
                (
                    "img-type missing radius -> no lambda_sdd",
                    SettingsManager(t).derive_processing_calibration(),
                    {},
                )
            )

        problems = [(label, got, want) for label, got, want in cases if got != want]
        pass_test = not problems
        if pass_test:
            print(
                "\nTesting SettingsManager.derive_processing_calibration"
                " ..... \033[0;32mPASSED\033[0;3140m"
            )
        else:
            print(
                "\nTesting SettingsManager.derive_processing_calibration"
                " ..... \033[0;31mFAILED\033[0;3140m"
            )
            for label, got, want in problems:
                print(f"  case {label!r}: got={got}, want={want}")
        self.log_results(pass_test, "SettingsManager.derive_processing_calibration")
        self.assertTrue(
            pass_test, f"derive_processing_calibration contract drift: {problems}"
        )

    ####### QF _apply_existing_or_default_bg REGRESSION #######
    def testApplyExistingOrDefaultBgRespectsUserChoice(self):
        """
        Regression for the "Load Settings then reprocess silently
        reverts to bgsub='None'" bug.

        Reproduced via GUI: open image with no usable bg config ->
        first run cached info['bgsub']='None' and
        info['result_bg'] = {'method': 'None', 'final_params': {}, ...}
        in qf_cache. User then 'Load Settings...' (sets widget to
        'Circularly-symmetric') and re-process. updateInfo writes the
        new bgsub to info, but result_bg is still the stale pickle.
        searchBackground finds no manual / auto / optimization match
        and falls back to _apply_existing_or_default_bg, which used
        to treat the literal string 'None' from the prior pickle as
        a valid "existing" method to reuse -- silently overwriting
        info['bgsub'] back to 'None' and corrupting the new pickle.

        This test exercises the helper directly with the two
        scenarios it has to distinguish:

          1. Caller picked a real method this run, prior pickle's
             result_bg.method is the literal 'None'. The caller's
             choice must win and result_bg must be rebuilt from
             current info.
          2. Caller did NOT pick a method (bgsub='None'/None) but a
             usable prior configuration is on file. The sticky
             reuse path must still kick in.
        """
        try:
            from ..modules.QuadrantFolder import QuadrantFolder
        except ImportError:
            from modules.QuadrantFolder import QuadrantFolder

        problems = []

        # Scenario 1: user chose 'Circularly-symmetric', stale pickle
        # holds the literal-string 'None' method with empty params.
        qf1 = QuadrantFolder.__new__(QuadrantFolder)
        qf1.info = {
            "bgsub": "Circularly-symmetric",
            "cirmin": 0.0,
            "cirmax": 25.0,
            "radial_bin": 10,
            "smooth": 0.1,
            "tension": 1.0,
            "result_bg": {
                "method": "None",
                "final_params": {},
                "selected_configuration_name": "-",
                "optimized": False,
            },
        }
        qf1._apply_existing_or_default_bg()

        if qf1.info["bgsub"] != "Circularly-symmetric":
            problems.append(
                f"Scenario 1: bgsub was silently reverted to "
                f"{qf1.info['bgsub']!r} (expected 'Circularly-symmetric')"
            )
        if qf1.info["result_bg"]["method"] != "Circularly-symmetric":
            problems.append(
                f"Scenario 1: result_bg.method = "
                f"{qf1.info['result_bg']['method']!r} (expected "
                f"'Circularly-symmetric')"
            )
        expected_params = {
            "smooth": 0.1,
            "tension": 1.0,
            "radial_bin": 10,
            "cirmin": 0.0,
            "cirmax": 25.0,
        }
        if qf1.info["result_bg"]["final_params"] != expected_params:
            problems.append(
                f"Scenario 1: result_bg.final_params not rebuilt from "
                f"current info: got {qf1.info['result_bg']['final_params']!r} "
                f"(expected {expected_params!r})"
            )

        # Scenario 2: no method this run, prior usable result on file
        # -> sticky reuse should still work (no regression of legacy
        # behavior).
        qf2 = QuadrantFolder.__new__(QuadrantFolder)
        prior_params = {
            "smooth": 0.05,
            "tension": 1.0,
            "radial_bin": 10,
            "cirmin": 0,
            "cirmax": 25,
        }
        qf2.info = {
            "bgsub": "None",
            "result_bg": {
                "method": "Circularly-symmetric",
                "final_params": dict(prior_params),
                "selected_configuration_name": "-",
                "optimized": False,
            },
        }
        qf2._apply_existing_or_default_bg()

        if qf2.info["bgsub"] != "Circularly-symmetric":
            problems.append(
                f"Scenario 2: sticky reuse did not fire; bgsub = "
                f"{qf2.info['bgsub']!r} (expected 'Circularly-symmetric')"
            )
        if qf2.info.get("smooth") != 0.05:
            problems.append(
                f"Scenario 2: prior final_params not propagated back "
                f"to top-level info (smooth = {qf2.info.get('smooth')!r}, "
                f"expected 0.05)"
            )

        # Scenario 3: stale literal-string 'None' AND no method this
        # run -> no usable prior, no user choice. Should leave
        # everything coherent at 'None' (no crash, no resurrection of
        # the bogus stale state).
        qf3 = QuadrantFolder.__new__(QuadrantFolder)
        qf3.info = {
            "bgsub": "None",
            "result_bg": {
                "method": "None",
                "final_params": {},
                "selected_configuration_name": "-",
                "optimized": False,
            },
        }
        qf3._apply_existing_or_default_bg()

        if qf3.info["bgsub"] != "None":
            problems.append(
                f"Scenario 3: bgsub mutated unexpectedly to " f"{qf3.info['bgsub']!r}"
            )
        if qf3.info["result_bg"]["method"] != "None":
            problems.append(
                f"Scenario 3: result_bg.method mutated to "
                f"{qf3.info['result_bg']['method']!r}"
            )

        pass_test = not problems
        if pass_test:
            print(
                "\nTesting QF _apply_existing_or_default_bg ..... "
                "\033[0;32mPASSED\033[0;3140m"
            )
        else:
            print(
                "\nTesting QF _apply_existing_or_default_bg ..... "
                f"\033[0;31mFAILED\033[0;3140m\n  - " + "\n  - ".join(problems)
            )
        self.log_results(pass_test, "QF _apply_existing_or_default_bg")
        self.assertTrue(
            pass_test,
            "_apply_existing_or_default_bg regressed: " + "; ".join(problems),
        )

    ####### QF FINGERPRINT WIDGET-TRUNCATION REGRESSION #######
    def testQFFingerprintIgnoresWidgetTruncation(self):
        """
        Regression for the "loss drifts by ~1e-4 across image switches"
        bug.

        Symptom: with bgsub=Circularly-symmetric and the same image,
        bgSum/symmetry are identical across repeated GUI image switches
        but loss varies in the 4th-5th decimal. Root cause is a
        round-trip precision loss on info fields that are
        *computed-on-demand* by the pipeline (evaluation_baseline,
        synthetic_amplitude/sigma_x/sigma_y, m1, layer_line_width) and
        then read back through a QDoubleSpinBox(decimals=2)/QSpinBox in
        getFlags(). The truncated widget value overwrites the
        high-precision pickle value during updateInfo(), so
        computeFingerprint() hashes a different number than the
        fingerprint stored in the pickle -> fast path is rejected ->
        slow path re-runs evaluateResult() with the truncated baseline
        -> loss differs by ~1e-4. Fix: add these keys to
        _NON_FINGERPRINT_KEYS so the widget round-trip can no longer
        invalidate the fast path.

        This test exercises the fingerprint slice computeFingerprint()
        actually hashes, with no Qt dependency.
        """
        import json, hashlib

        try:
            from ..modules.QuadrantFolder import QuadrantFolder
        except ImportError:
            from modules.QuadrantFolder import QuadrantFolder

        non_fp = set(QuadrantFolder._NON_FINGERPRINT_KEYS)
        non_img = set(QuadrantFolder._IMAGE_ARRAY_KEYS)

        def normalize(v):
            if isinstance(v, dict):
                return {k: normalize(v[k]) for k in sorted(v.keys(), key=str)}
            if isinstance(v, set):
                return sorted([normalize(x) for x in v], key=str)
            if isinstance(v, (list, tuple)):
                return [normalize(x) for x in v]
            return v

        def params_hash(info):
            params = {
                k: normalize(v)
                for k, v in info.items()
                if k not in non_fp and k not in non_img
            }
            blob = json.dumps(params, sort_keys=True, default=str).encode()
            return hashlib.sha256(blob).hexdigest()

        base = {
            "bgsub": "Circularly-symmetric",
            "cirmin": 0.0,
            "cirmax": 25.0,
            "rmin": 25,
            "rmax": 1533,
            "fixed_rmin": 25,
            "fixed_rmax": 1533,
            "optimize": False,
            "bg_options": 0,
            "downsample": 2,
        }
        # Values the pipeline writes back to info (full FP precision).
        high_prec = dict(
            base,
            **{
                "evaluation_baseline": 11234.567891234,  # decimals=2 widget
                "synthetic_amplitude": 543.7,  # decimals=0 widget
                "synthetic_sigma_x": 4.3137081,  # decimals=2 widget
                "synthetic_sigma_y": 8.6274163,  # decimals=2 widget
                "m1": 100,  # int spinbox
                "layer_line_width": 5,  # int spinbox
            },
        )
        # The same info after a getFlags() round-trip through Qt spinboxes.
        widget_trunc = dict(
            base,
            **{
                "evaluation_baseline": 11234.57,
                "synthetic_amplitude": 544.0,
                "synthetic_sigma_x": 4.31,
                "synthetic_sigma_y": 8.63,
                "m1": 100,
                "layer_line_width": 5,
            },
        )
        # A genuine parameter change -- fingerprint must still reject this.
        real_change = dict(high_prec, cirmin=2.0)

        problems = []
        if params_hash(high_prec) != params_hash(widget_trunc):
            problems.append(
                "fingerprint still drifts when widget truncation changes "
                "computed-default fields; expected the round-trip to be a "
                "no-op"
            )
        if params_hash(high_prec) == params_hash(real_change):
            problems.append(
                "fingerprint no longer detects a real parameter change "
                "(cirmin 0.0 -> 2.0); _NON_FINGERPRINT_KEYS is overreaching"
            )
        # Belt-and-suspenders: every key we documented as widget-truncated
        # must in fact be excluded from the fingerprint.
        for k in QuadrantFolder._WIDGET_TRUNCATED_DEFAULT_KEYS:
            if k not in non_fp:
                problems.append(
                    f"_WIDGET_TRUNCATED_DEFAULT_KEYS lists {k!r} but it is "
                    f"not in _NON_FINGERPRINT_KEYS"
                )

        pass_test = not problems
        if pass_test:
            print(
                "\nTesting QF fingerprint widget-truncation stability ..... "
                "\033[0;32mPASSED\033[0;3140m"
            )
        else:
            print(
                "\nTesting QF fingerprint widget-truncation stability ..... "
                f"\033[0;31mFAILED\033[0;3140m\n  - " + "\n  - ".join(problems)
            )
        self.log_results(pass_test, "QF fingerprint widget-truncation stability")
        self.assertTrue(
            pass_test,
            "QF fingerprint widget-truncation regression: " + "; ".join(problems),
        )

    ####### DIFFRACTION TEST #######
    def testHeadlessMarDiffraction(self):
        mar_dir = os.path.join(self.currdir, "testImages", "MARimages")
        for filename in os.listdir(mar_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(mar_dir, filename)
                DIImageWindowh(
                    filename,
                    mar_dir,
                    True,
                    True,
                    os.path.join(mar_dir, "disettings.json"),
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "di", "-h", "-i", f, "-s", os.path.join(mar_dir, "disettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless Diffraction is equivalent to GUI Diffraction\033[0;3140m"
        )
        generated_results = os.path.join(mar_dir, "di_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "MARimages", "di_results", "summary.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(4)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(4)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting Diffraction on {mar_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing Diffraction on {mar_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "Diffraction MAR Image")
        self.assertTrue(
            pass_test, "Diffraction Image Headless Test for MAR image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(mar_dir, "di_cache")):
            shutil.rmtree(os.path.join(mar_dir, "di_cache"))

    def testHeadlessEigerDiffraction(self):
        eiger_dir = os.path.join(self.currdir, "testImages", "EIGERimages")
        for filename in os.listdir(eiger_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(eiger_dir, filename)
                DIImageWindowh(
                    filename,
                    eiger_dir,
                    True,
                    True,
                    os.path.join(eiger_dir, "disettings.json"),
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "di", "-h", "-i", f, "-s", os.path.join(eiger_dir, "disettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless Diffraction is equivalent to GUI Diffraction\033[0;3140m"
        )
        generated_results = os.path.join(eiger_dir, "di_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "EIGERimages", "di_results", "summary.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(4)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(4)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting Diffraction on {eiger_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing Diffraction on {eiger_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "Diffraction EIGER Image")
        self.assertTrue(
            pass_test, "Diffraction Image Headless Test for EIGER image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(eiger_dir, "di_cache")):
            shutil.rmtree(os.path.join(eiger_dir, "di_cache"))

    def testHeadlessPilatusDiffraction(self):
        pilatus_dir = os.path.join(self.currdir, "testImages", "PILATUSimages")
        for filename in os.listdir(pilatus_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(pilatus_dir, filename)
                DIImageWindowh(
                    filename,
                    pilatus_dir,
                    True,
                    True,
                    os.path.join(pilatus_dir, "disettings.json"),
                )
                # subprocess.Popen([self.run_cmd, os.path.join(self.currdir, "..", "main.py"), "di", "-h", "-i", f, "-s", os.path.join(pilatus_dir, "disettings.json"), "-d"], cwd=self.currdir).wait()

        print(
            f"\033[3;33m\nVerifying that generated headless Diffraction is equivalent to GUI Diffraction\033[0;3140m"
        )
        generated_results = os.path.join(pilatus_dir, "di_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "PILATUSimages", "di_results", "summary.csv"
        )
        # pass_test = True
        # file1 = pd.read_csv(generated_results).applymap(custom_round) # .round(4)
        # file2 = pd.read_csv(release_results).applymap(custom_round) # .round(4)
        # res = pd.merge(file1, file2)
        # if len(res.index) != len(file1.index):
        #     pass_test = False
        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=rtol,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting Diffraction on {pilatus_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing Diffraction on {pilatus_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "Diffraction PILATUS Image")
        self.assertTrue(
            pass_test, "Diffraction Image Headless Test for PILATUS image failed."
        )

        # Remove cache folders
        if os.path.exists(os.path.join(pilatus_dir, "di_cache")):
            shutil.rmtree(os.path.join(pilatus_dir, "di_cache"))

    ####### PROJECTION TRACES TEST #######
    def testHeadlessMarPTConvexHullVertical(self):
        """Test ProjectionTraces with MAR_PT_Convex_Hull_Vertical (new format with embedded box config)"""
        pt_dir = os.path.join(self.currdir, "testImages", "MAR_PT_Convex_Hull_Vertical")
        for filename in os.listdir(pt_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(pt_dir, filename)
                ProjectionTracesh(
                    f, True, True, os.path.join(pt_dir, "ptsettings.json")
                )

        print(
            f"\033[3;33m\nVerifying that generated headless ProjectionTraces is equivalent to GUI ProjectionTraces\033[0;3140m"
        )
        generated_results = os.path.join(pt_dir, "pt_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "MAR_PT_Convex_Hull_Vertical", "summary.csv"
        )

        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=1,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting ProjectionTraces on {pt_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing ProjectionTraces on {pt_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "ProjectionTraces MAR_PT_Convex_Hull_Vertical")
        self._compareToGuiBaselineIfPresent(
            pt_dir,
            generated_results,
            "ProjectionTraces MAR_PT_Convex_Hull_Vertical",
            gui_subdir="pt_results_gui",
            gui_filename="summary.csv",
            ignore_cols=(),
            rtol_override=1,
        )
        self.assertTrue(
            pass_test,
            "ProjectionTraces Image Headless Test for MAR_PT_Convex_Hull_Vertical failed.",
        )

        # Remove cache folders
        if os.path.exists(os.path.join(pt_dir, "pt_cache")):
            shutil.rmtree(os.path.join(pt_dir, "pt_cache"))

    def testHeadlessEigerPTConvexHullVertical(self):
        """Test ProjectionTraces with EIGER_PT_Convex_Hull_Vertical (new format with embedded box config)"""
        pt_dir = os.path.join(
            self.currdir, "testImages", "EIGER_PT_Convex_Hull_Vertical"
        )
        for filename in os.listdir(pt_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(pt_dir, filename)
                ProjectionTracesh(
                    f, True, True, os.path.join(pt_dir, "ptsettings.json")
                )

        print(
            f"\033[3;33m\nVerifying that generated headless ProjectionTraces is equivalent to GUI ProjectionTraces\033[0;3140m"
        )
        generated_results = os.path.join(pt_dir, "pt_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "EIGER_PT_Convex_Hull_Vertical", "summary.csv"
        )

        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=1,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting ProjectionTraces on {pt_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing ProjectionTraces on {pt_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "ProjectionTraces EIGER_PT_Convex_Hull_Vertical")
        self._compareToGuiBaselineIfPresent(
            pt_dir,
            generated_results,
            "ProjectionTraces EIGER_PT_Convex_Hull_Vertical",
            gui_subdir="pt_results_gui",
            gui_filename="summary.csv",
            ignore_cols=(),
            rtol_override=1,
        )
        self.assertTrue(
            pass_test,
            "ProjectionTraces Image Headless Test for EIGER_PT_Convex_Hull_Vertical failed.",
        )

        # Remove cache folders
        if os.path.exists(os.path.join(pt_dir, "pt_cache")):
            shutil.rmtree(os.path.join(pt_dir, "pt_cache"))

    def testHeadlessPTFittingGaussiansHorizontal(self):
        """Test ProjectionTraces with PT_FittingGaussians_Horizontal (Gaussian fitting, horizontal box, quadrant folded)"""
        pt_dir = os.path.join(
            self.currdir, "testImages", "PT_FittingGaussians_Horizontal"
        )
        for filename in os.listdir(pt_dir):
            _, ext = os.path.splitext(str(filename))
            if ext in self.input_types:
                f = os.path.join(pt_dir, filename)
                ProjectionTracesh(
                    f, True, True, os.path.join(pt_dir, "ptsettings.json")
                )

        print(
            f"\033[3;33m\nVerifying that generated headless ProjectionTraces is equivalent to GUI ProjectionTraces\033[0;3140m"
        )
        generated_results = os.path.join(pt_dir, "pt_results", "summary.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "PT_FittingGaussians_Horizontal", "summary.csv"
        )

        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=ignore_columns,
            sort_key=sort_key,
            rtol=1,
            atol=atol,
        )
        if not pass_test:
            print(
                f"\nTesting ProjectionTraces on {pt_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing ProjectionTraces on {pt_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )
        self.log_results(pass_test, "ProjectionTraces PT_FittingGaussians_Horizontal")
        self._compareToGuiBaselineIfPresent(
            pt_dir,
            generated_results,
            "ProjectionTraces PT_FittingGaussians_Horizontal",
            gui_subdir="pt_results_gui",
            gui_filename="summary.csv",
            ignore_cols=(),
            rtol_override=1,
        )
        self.assertTrue(
            pass_test,
            "ProjectionTraces Image Headless Test for PT_FittingGaussians_Horizontal failed.",
        )

        # Remove cache folders
        if os.path.exists(os.path.join(pt_dir, "pt_cache")):
            shutil.rmtree(os.path.join(pt_dir, "pt_cache"))

    def testHeadlessAISE(self):
        aise_dir = os.path.join(self.currdir, "test_images")
        aise_settings = os.path.join(self.currdir, "test_images", "aismesettings.json")

        AddIntensitiesExph(aise_dir, aise_settings, "folder", "aise")

        print(
            f"\033[3;33m\nVerifying that generated headless AISE is equivalent to GUI AISE\033[0;3140m"
        )
        generated_results = os.path.join(aise_dir, "aise_results", "intensities.csv")
        release_results = os.path.join(
            self.currdir, "testResults", "AISEimages", "intensities.csv"
        )

        pass_test = True

        pass_test = compare_csv_files(
            generated_results,
            release_results,
            ignore_columns=[2],
            sort_key=sort_key,
            rtol=1,
            atol=1e-3,
        )

        if not pass_test:
            print(
                f"\nTesting AISEHeadless on {aise_dir} ..... \033[0;31mFAILED\033[0;3140m\033[0;3840m"
            )
            print(
                "Compare the following files for more information:\n"
                "File generated for testing: {p1}\nReference file: {p2}\n".format(
                    p1=generated_results, p2=release_results
                )
            )
        else:
            print(
                f"Testing AISEHeadless on {aise_dir} ..... \033[0;32mPASSED\033[0;3140m"
            )

        self.log_results(pass_test, "AISE Results")
        self.assertTrue(pass_test, "AISE Image Headless Test for images failed.")

        results_dir = os.path.join(aise_dir, "aise_results")
        if os.path.exists(results_dir):
            shutil.rmtree(results_dir)

    ############################
    def log_results(self, pass_test, testname):
        """
        Save the result in the log file
        """
        if pass_test:
            result = "pass"
        else:
            result = "fail"
        with open(self.logname, "a") as lf:
            lf.write(f"{testname} Test: {result}\n")


def custom_round(x):
    if isinstance(x, float) or isinstance(x, int):
        if np.isnan(x):  # Check for NaN
            return x
        else:
            if abs(x) > 0:
                return round(x, N - int(floor(log10(abs(x)))))
            else:
                return x
    else:
        return x


def compare_csv_files(
    file1,
    file2,
    ignore_columns=None,
    sort_key=None,
    rtol=1e-03,
    atol=1e-05,
    ignore_keys=["date", "version"],
    column_atol_overrides=None,
):
    # Read the CSV files into DataFrames
    df1 = pd.read_csv(file1)
    df2 = pd.read_csv(file2)

    if ignore_keys is not None:
        df1 = df1.drop(
            columns=[col for col in ignore_keys if col in df1.columns], errors="ignore"
        )
        df2 = df2.drop(
            columns=[col for col in ignore_keys if col in df2.columns], errors="ignore"
        )

    # Ensure both DataFrames have the same shape
    if df1.shape != df2.shape:
        return False

    # Ensure both DataFrames have the same columns
    if list(df1.columns) != list(df2.columns):
        return False

    # Adjust for ignore_columns starting from 1
    if ignore_columns:
        ignore_columns = [col - 1 for col in ignore_columns]

    # Sort by the specified sort key if provided (convert 1-based to 0-based index)
    if sort_key:
        sort_key -= 1
        if sort_key < 0 or sort_key >= df1.shape[1]:
            raise ValueError("sort_key is out of range.")
        df1 = df1.sort_values(by=df1.columns[sort_key]).reset_index(drop=True)
        df2 = df2.sort_values(by=df2.columns[sort_key]).reset_index(drop=True)

    # Compare each column
    for idx, column in enumerate(df1.columns):
        if ignore_columns and idx in ignore_columns:
            continue

        if column not in df2.columns:
            print("column not in df2", column)
            return False

        # Check if the column is numeric
        if pd.api.types.is_numeric_dtype(df1[column]) and pd.api.types.is_numeric_dtype(
            df2[column]
        ):
            # Handle NaN values by treating them as equal
            values1 = df1[column].fillna(0).values
            values2 = df2[column].fillna(0).values
            column_atol = (column_atol_overrides or {}).get(column)
            equal = numeric_values_match(
                values1,
                values2,
                rtol=rtol,
                atol=atol,
                column_atol_override=column_atol,
            )
            if not equal:
                print("Not Equal: ", column)
                print("df1:", values1)
                print("df2:", values2)
                return False
        else:
            # Handle non-numeric columns, treating NaNs as equal
            df1[column] = df1[column].astype(str).fillna("")
            df2[column] = df2[column].astype(str).fillna("")
            if not df1[column].equals(df2[column]):
                print("notequal", column)
                return False

    return True


if __name__ == "__main__":
    unittest.main(verbosity=2)
