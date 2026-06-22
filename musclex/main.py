#!/usr/bin/python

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
import unittest
from musclex import __version__
from musclex.ui.pyqt_utils import *
from musclex.utils.file_manager import getImgFiles
from musclex.utils.exception_handler import handlers
from musclex.tests.module_test import MuscleXTest
from musclex.tests.musclex_tester import MuscleXGlobalTester
from musclex.tests.environment_tester import EnvironmentTester
from musclex import stylesheet

if sys.platform in handlers:
    sys.excepthook = handlers[sys.platform]


def _print_eq_headless_help():
    """
    Print a focused usage / help message for ``musclex eq -h``.

    Why this exists:
        Running ``musclex eq -h`` without ``-i``/``-f`` previously fell
        through to the generic top-level help, which buries the
        headless-specific arguments and does not mention resource
        control hooks. Beamline operators integrating MuscleX into
        control software need this information up front, so we surface
        a dedicated help block for the headless Equator entry point.

    The message lists required/optional arguments, common usage
    examples, and the recommended resource-control patterns
    (``MUSCLEX_WORKERS`` and ``taskset``) for shared data servers.
    It also resolves and prints the currently active worker limit so
    operators can confirm their environment settings at a glance.
    """
    import multiprocessing

    # Resolve the effective worker limit using the same logic as
    # EQStartWindowh._resolve_worker_limit, so the printed value
    # matches what a real run would actually use.
    env_val = os.environ.get("MUSCLEX_WORKERS")
    try:
        cpu_n = multiprocessing.cpu_count() or 2
    except NotImplementedError:
        cpu_n = 2

    if env_val is not None:
        try:
            resolved = max(1, int(env_val))
            worker_source = f"from MUSCLEX_WORKERS={env_val}"
        except (TypeError, ValueError):
            resolved = max(1, cpu_n - 2)
            worker_source = f"MUSCLEX_WORKERS={env_val!r} is invalid, using default"
    else:
        resolved = max(1, cpu_n - 2)
        worker_source = (
            f"default (cpu_count {cpu_n} - 2; set MUSCLEX_WORKERS to override)"
        )

    lines = [
        "",
        "Equator (headless) - musclex eq -h",
        "",
        "Usage:",
        "  musclex eq -h (-i <file> | -f <folder>) [-s <config.json>] [-d] [-o <output_dir>]",
        "",
        "Arguments:",
        "  -i <filename>            Process a single image file",
        "  -f <foldername>          Process every supported image in a folder (or .h5 file)",
        "  -s <config.json>         Optional. Settings file saved from the GUI",
        "                           (File > Save the current settings)",
        "  -d                       Optional. Delete existing cache before processing",
        "  -o, --output-dir <dir>   Optional. Directory for results, cache, and settings",
        "                           (defaults to the input directory when writable)",
        "",
        "Examples:",
        "  musclex eq -h -i sample.tif -s config.json",
        "  musclex eq -h -f /data/folder -s config.json -o /data/results",
        "  musclex eq -h -i failedcases.txt          # rerun only previously failed files",
        "",
        "Resource control (useful on shared beamline data servers):",
        f"  Current worker limit : {resolved}  ({worker_source})",
        "",
        "  MUSCLEX_WORKERS=<n> musclex eq -h -f /data/folder -s config.json",
        "      Cap concurrent worker processes to <n>",
        "",
        "  taskset -c 0-3 musclex eq -h -f /data/folder -s config.json",
        "      Pin MuscleX and all of its child workers to logical CPUs 0-3 (Linux)",
        "",
        "  taskset -c 0-3 env MUSCLEX_WORKERS=4 musclex eq -h -f /data/folder -s config.json",
        "      Hard cap on which cores may be used, plus a soft cap on worker count",
        "",
        "More details: https://musclex.readthedocs.io",
        "",
    ]
    print("\n".join(lines))


def main(arguments=None):
    in_types = [
        ".adsc",
        ".cbf",
        ".edf",
        ".fit2d",
        ".mar345",
        ".marccd",
        ".pilatus",
        ".tif",
        ".tiff",
        ".smv",
    ]
    h5_types = [".h5", ".hdf5"]
    if arguments is None:
        arguments = sys.argv

    # XV accepts an optional image/frame request and acts as a cross-platform
    # single-instance application. Handle it before the legacy argument-count
    # dispatcher, which only recognizes shortcuts with exactly one argument.
    if len(arguments) >= 2 and arguments[1] == "xv":
        from musclex.ui.xv_single_instance import run_xv

        sys.exit(run_xv(list(arguments), stylesheet.stylesheet))

    run = True
    if len(arguments) == 2:
        prog = arguments[1]
        """
        if prog == 'eq':
            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            from musclex.ui.EQStartWindow import EQStartWindow
            myapp = EQStartWindow() # Even if 'myapp' isn't used after, it is necessary for the windows to show on the screen
            sys.exit(app.exec_())
        """
        if prog == "eq":
            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            from musclex.ui.EQStartWindow import EQStartWindow

            myapp = (
                EQStartWindow()
            )  # Even if 'myapp' isn't used after, it is necessary for the windows to show on the screen
            sys.exit(app.exec_())
        elif prog == "qf":
            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            from musclex.ui.QuadrantFoldingGUI import QuadrantFoldingGUI

            myapp = QuadrantFoldingGUI()
            sys.exit(app.exec())
        elif prog == "di":
            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            from musclex.ui.ScanningDiffractionGUI import ScanningDiffractionGUI

            myapp = ScanningDiffractionGUI()
            sys.exit(app.exec_())
        elif prog == "dc":
            from musclex.ui.diffraction_centroids import DiffractionCentroidStartWindow

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = DiffractionCentroidStartWindow()
            sys.exit(app.exec_())
        elif prog == "ddf":
            from musclex.ui.ddf_processor import DDFWindow

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = DDFWindow()
            sys.exit(app.exec_())
        elif prog == "pt":
            from musclex.ui.ProjectionTracesGUI import ProjectionTracesGUI

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = ProjectionTracesGUI()
            sys.exit(app.exec_())
        elif prog == "aise":
            from musclex.ui.AddIntensitiesSingleExp import AddIntensitiesSingleExp

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = AddIntensitiesSingleExp()
            sys.exit(app.exec_())
        elif prog == "aime":
            from musclex.ui.AddIntensitiesMultipleExp import AddIntensitiesMultipleExp

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = AddIntensitiesMultipleExp()
            sys.exit(app.exec_())
        elif prog == "aisme":
            from musclex.ui.AddIntensitiesExp import AIStartWindow

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = AIStartWindow()
            sys.exit(app.exec_())
        elif prog == "tdi":
            from musclex.ui.TotalDiffractionIntensity import TotalDiffractionIntensity

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = TotalDiffractionIntensity()
            sys.exit(app.exec_())
        elif prog == "qfce":
            print("Checkpoint 1")
            from musclex.ui.QFCenterExamine import QFCenterExamine

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = QFCenterExamine()
            sys.exit(app.exec_())
        elif prog == "gui":
            from musclex.launcher import LauncherForm

            app = QApplication(sys.argv)
            app.setStyle("Fusion")
            app.setStyleSheet(stylesheet.stylesheet)
            myapp = LauncherForm.main()
            sys.exit(app.exec_())
        elif prog == "test_global":
            suite = unittest.TestSuite()
            suite.addTest(MuscleXGlobalTester("testHeadlessMarEquator"))
            suite.addTest(MuscleXGlobalTester("testHeadlessEigerEquator"))
            suite.addTest(MuscleXGlobalTester("testHeadlessPilatusEquator"))
            suite.addTest(MuscleXGlobalTester("testHeadlessMarQuadrantFolder"))
            suite.addTest(MuscleXGlobalTester("testHeadlessEigerQuadrantFolder"))
            suite.addTest(MuscleXGlobalTester("testHeadlessPilatusQuadrantFolder"))
            suite.addTest(MuscleXGlobalTester("testHeadlessMarDiffraction"))
            suite.addTest(MuscleXGlobalTester("testHeadlessEigerDiffraction"))
            suite.addTest(MuscleXGlobalTester("testHeadlessPilatusDiffraction"))
            suite.addTest(MuscleXGlobalTester("testHeadlessMarProjectionTraces"))
            suite.addTest(MuscleXGlobalTester("testHeadlessEigerProjectionTraces"))
            suite.addTest(MuscleXGlobalTester("testHeadlessPilatusProjectionTraces"))
            runner = unittest.TextTestRunner()
            runner.run(suite)
            sys.exit()
        elif prog == "test_impl":
            from musclex.utils.zip_download import download_zip_pickles

            download_zip_pickles(os.path.dirname(__file__))
            suite = unittest.TestSuite()
            suite.addTest(MuscleXTest("testEquatorImage"))
            suite.addTest(MuscleXTest("testQuadrantFolder"))
            suite.addTest(MuscleXTest("testDiffractionCentroids"))
            suite.addTest(MuscleXTest("testProjectionTraces"))
            suite.addTest(MuscleXTest("testScanningDiffraction"))
            suite.addTest(MuscleXTest("testHDFRead"))
            suite.addTest(MuscleXTest("testOpenCLDevice"))
            suite.addTest(MuscleXTest("testGPUIntegratePyFAI"))
            runner = unittest.TextTestRunner()
            runner.run(suite)
            sys.exit()
        elif prog == "test_env":
            suite = unittest.TestSuite()
            suite.addTest(EnvironmentTester("testEnvironment"))
            runner = unittest.TextTestRunner()
            runner.run(suite)
            sys.exit()
        elif prog == "test_gpu":
            suite = unittest.TestSuite()
            suite.addTest(MuscleXTest("testOpenCLDevice"))
            suite.addTest(MuscleXTest("testGPUIntegratePyFAI"))
            runner = unittest.TextTestRunner()
            runner.run(suite)
            sys.exit()
        else:
            run = False

    elif len(arguments) >= 3 and arguments[1] == "eq" and arguments[2] == "-h":
        # Lowered the length threshold from 5 to 3 so that bare
        # ``musclex eq -h`` (no -i/-f) reaches this branch and gets a
        # focused help message via `_print_eq_headless_help` instead of
        # falling through to the generic top-level usage block.
        inputsetting = False
        delcache = False
        run = True
        i = 3
        settingspath = "empty"
        output_dir = None
        # Initialize filename so we can distinguish "no input given" from
        # "input given but other args malformed".
        filename = None
        while i < len(arguments):
            if arguments[i] == "-s":
                inputsetting = True
                if i + 1 < len(arguments) and len(arguments[i + 1]) > 5:
                    _, ext = os.path.splitext(str(arguments[i + 1]))
                    if ext == ".json" and os.path.isfile(arguments[i + 1]):
                        i = i + 1
                        settingspath = arguments[i]
                    else:
                        print("Please provide the right settings file")
                        run = False
            elif arguments[i] == "-d":
                delcache = True
            elif arguments[i] == "-o" or arguments[i] == "--output-dir":
                i = i + 1
                output_dir = arguments[i]
            elif arguments[i] == "-i" or arguments[i] == "-f":
                i = i + 1
                filename = arguments[i]
            else:
                run = False
                break
            i = i + 1
        # No input file/folder was supplied (e.g. plain ``musclex eq -h``
        # or ``musclex eq -h -s config.json``). Show the dedicated
        # headless help instead of crashing on ``filename=None``.
        if run and filename is None:
            _print_eq_headless_help()
            sys.exit(0)
        if run:
            from musclex.headless.EQStartWindowh import EQStartWindowh

            EQStartWindowh(
                filename, inputsetting, delcache, settingspath, output_dir=output_dir
            )
            sys.exit()

    elif len(arguments) >= 5 and arguments[1] == "di" and arguments[2] == "-h":
        inputsetting = False
        delcache = False
        run = True
        i = 3
        settingspath = "empty"
        processFolder = False
        output_dir = None
        while i < len(arguments):
            if arguments[i] == "-s":
                inputsetting = True
                if i + 1 < len(arguments) and len(arguments[i + 1]) > 5:
                    _, ext = os.path.splitext(str(arguments[i + 1]))
                    if ext == ".json" and os.path.isfile(arguments[i + 1]):
                        i = i + 1
                        settingspath = arguments[i]
                    else:
                        print("Please provide the right settings file")
                        run = False
            elif arguments[i] == "-d":
                delcache = True
            elif arguments[i] == "-o" or arguments[i] == "--output-dir":
                i = i + 1
                output_dir = arguments[i]
            elif arguments[i] == "-i" or arguments[i] == "-f":
                if arguments[i] == "-f":
                    processFolder = True
                i = i + 1
                fullfilename = arguments[i]
                is_hdf5 = os.path.splitext(fullfilename)[1] in h5_types
                if not processFolder and not is_hdf5:
                    filePath, fileName = os.path.split(fullfilename)
                else:
                    filePath = fullfilename
            else:
                run = False
                break
            i = i + 1
        if run:
            if not processFolder and not is_hdf5:
                from musclex.headless.DIImageWindowh import DIImageWindowh

                DIImageWindowh(
                    str(fileName),
                    str(filePath),
                    inputsetting,
                    delcache,
                    settingspath,
                    output_dir=output_dir,
                )
                sys.exit()
            else:
                from musclex.headless.DIBatchWindowh import DIBatchWindowh

                DIBatchWindowh(
                    str(filePath),
                    inputsetting,
                    delcache,
                    settingspath,
                    output_dir=output_dir,
                )
                sys.exit()

    elif len(arguments) >= 5 and arguments[1] == "qf" and arguments[2] == "-h":
        inputsetting = False
        delcache = False
        run = True
        i = 3
        settingspath = "empty"
        output_dir = None
        # --num-images: optional cap on how many patterns to process in a
        # folder/HDF5 batch run. None (default) processes every image.
        num_images = None
        while i < len(arguments):
            if arguments[i] == "-s":
                inputsetting = True
                if i + 1 < len(arguments) and len(arguments[i + 1]) > 5:
                    _, ext = os.path.splitext(str(arguments[i + 1]))
                    if ext == ".json" and os.path.isfile(arguments[i + 1]):
                        i = i + 1
                        settingspath = arguments[i]
                    else:
                        print("Please provide the right settings file")
                        run = False
            elif arguments[i] == "-d":
                delcache = True
            elif arguments[i] == "-o" or arguments[i] == "--output-dir":
                i = i + 1
                output_dir = arguments[i]
            elif arguments[i] == "--num-images":
                i = i + 1
                try:
                    num_images = int(arguments[i])
                except (IndexError, ValueError):
                    print("--num-images requires an integer value")
                    run = False
                    break
                if num_images <= 0:
                    print("--num-images must be a positive integer")
                    run = False
                    break
            elif arguments[i] == "-i" or arguments[i] == "-f":
                is_file = arguments[i] == "-i"
                i = i + 1
                filename = arguments[i]
            else:
                run = False
                break
            i = i + 1
        if run:
            from musclex.headless.QuadrantFoldingh import QuadrantFoldingh

            if is_file and os.path.splitext(str(filename))[1] not in h5_types:
                QuadrantFoldingh(
                    filename,
                    inputsetting,
                    delcache,
                    settingspath,
                    output_dir=output_dir,
                )
            else:
                from multiprocessing import Lock, Process, cpu_count

                lock = Lock()
                procs = []
                max_procs = min(8, (cpu_count() - 2) // 3)
                imgList = os.listdir(filename) if not is_file else [filename]
                imgList.sort()
                # Number of patterns dispatched so far; used to honor the
                # optional --num-images cap (None means process all).
                processed = 0
                for image in imgList:
                    if num_images is not None and processed >= num_images:
                        break
                    file_name = (
                        os.path.join(filename, image) if not is_file else filename
                    )
                    if os.path.isfile(file_name):
                        _, ext = os.path.splitext(str(file_name))
                        if ext in in_types:
                            print("filename is", file_name)
                            proc = Process(
                                target=QuadrantFoldingh,
                                args=(
                                    file_name,
                                    inputsetting,
                                    delcache,
                                    settingspath,
                                    lock,
                                ),
                                kwargs={"output_dir": output_dir},
                            )
                            procs.append(proc)
                            proc.start()
                            processed += 1
                        elif ext in h5_types:
                            hdir_path, himgList, _, hfileList, _ = getImgFiles(
                                str(file_name), headless=True
                            )
                            for ind in range(len(himgList)):
                                if num_images is not None and processed >= num_images:
                                    break
                                print("filename is", himgList[ind])
                                proc = Process(
                                    target=QuadrantFoldingh,
                                    args=(
                                        file_name,
                                        inputsetting,
                                        delcache,
                                        settingspath,
                                        lock,
                                        hdir_path,
                                        himgList,
                                        ind,
                                        hfileList,
                                        ext,
                                    ),
                                    kwargs={"output_dir": output_dir},
                                )
                                procs.append(proc)
                                proc.start()
                                processed += 1
                                if len(procs) >= max_procs:
                                    for proc in procs:
                                        proc.join()
                                    procs = []
                    if len(procs) >= max_procs:
                        for proc in procs:
                            proc.join()
                        procs = []
                for proc in procs:
                    proc.join()
                sys.exit()
    elif len(arguments) >= 5 and arguments[1] == "pt" and arguments[2] == "-h":
        inputsetting = False
        delcache = False
        run = True
        i = 3
        settingspath = "empty"
        output_dir = None
        while i < len(arguments):
            if arguments[i] == "-s":
                inputsetting = True
                if i + 1 < len(arguments) and len(arguments[i + 1]) > 5:
                    _, ext = os.path.splitext(str(arguments[i + 1]))
                    if ext == ".json" and os.path.isfile(arguments[i + 1]):
                        i = i + 1
                        settingspath = arguments[i]
                    else:
                        print("Please provide the right settings file")
                        run = False
            elif arguments[i] == "-d":
                delcache = True
            elif arguments[i] == "-o" or arguments[i] == "--output-dir":
                i = i + 1
                output_dir = arguments[i]
            elif arguments[i] == "-i" or arguments[i] == "-f":
                is_file = arguments[i] == "-i"
                i = i + 1
                filename = arguments[i]
            else:
                run = False
                break
            i = i + 1
        if run:
            from musclex.headless.ProjectionTracesh import ProjectionTracesh

            if is_file and os.path.splitext(str(filename))[1] not in h5_types:
                ProjectionTracesh(
                    filename,
                    inputsetting,
                    delcache,
                    settingspath,
                    output_dir=output_dir,
                )
            else:
                from multiprocessing import Lock, Process, cpu_count

                lock = Lock()
                procs = []
                imgList = os.listdir(filename) if not is_file else [filename]
                imgList.sort()
                for image in imgList:
                    file_name = (
                        os.path.join(filename, image) if not is_file else filename
                    )
                    if os.path.isfile(file_name):
                        _, ext = os.path.splitext(str(file_name))
                        if ext in in_types:
                            print("filename is", file_name)
                            proc = Process(
                                target=ProjectionTracesh,
                                args=(
                                    file_name,
                                    inputsetting,
                                    delcache,
                                    settingspath,
                                    lock,
                                ),
                                kwargs={"output_dir": output_dir},
                            )
                            procs.append(proc)
                            proc.start()
                        elif ext in h5_types:
                            hdir_path, himgList, _, hfileList, _ = getImgFiles(
                                str(file_name), headless=True
                            )
                            for ind in range(len(himgList)):
                                print("filename is", himgList[ind])
                                proc = Process(
                                    target=ProjectionTracesh,
                                    args=(
                                        file_name,
                                        inputsetting,
                                        delcache,
                                        settingspath,
                                        lock,
                                        hdir_path,
                                        himgList,
                                        ind,
                                        hfileList,
                                        ext,
                                    ),
                                    kwargs={"output_dir": output_dir},
                                )
                                procs.append(proc)
                                proc.start()
                                if len(procs) % cpu_count() == 0:
                                    for proc in procs:
                                        proc.join()
                                    procs = []
                    if len(procs) % cpu_count() == 0:
                        for proc in procs:
                            proc.join()
                        procs = []
                for proc in procs:
                    proc.join()
                    sys.exit()

    elif (
        len(arguments) >= 5
        and (arguments[1] == "aise" or arguments[1] == "aisme")
        and arguments[2] == "-h"
    ):
        i = 3
        run = True
        type = ""
        mode = ""
        settings_file = None
        while i < len(arguments):
            if arguments[i] == "-s":
                i = i + 1
                settings_file = arguments[i]
            elif arguments[i] == "-f":
                i = i + 1
                paths = arguments[i]
                type = "folder"
            elif arguments[i] == "-i":
                i = i + 1
                paths = arguments[i]
                type = "file"
            elif arguments[i] == "-m":
                i = i + 1
                mode = arguments[i]
            i = i + 1

        if settings_file is None:
            settings_file = "default"

        from musclex.headless.AddIntensitiesExph import AddIntensitiesExph

        if run:
            AddIntensitiesExph(paths, settings_file, type, mode)

    else:
        run = False

    if not run:
        print("\nYou're using Muscle X version " + str(__version__))
        print("\nPlease specify the program shortcut that you want to run")
        print("")
        print("  $ musclex [program]")
        print("")
        print("          xv [image] [--frame N] - X-Ray Viewer (reuses a running XV)")
        print("          eq [<-h>] - Equator (-h for headless version)")
        print("          di [<-h>] - Scanning Diffraction (-h for headless version)")
        print("          qf [<-h>] - Quadrant Folding (-h for headless version)")
        print("          pt [<-h>] - Projection Traces (-h for headless version)")
        print("          ddf - DDF Processor")
        print("          aise  - Add Intensities Single Experiment")
        print("          aisme - Add Intensities Single/Multiple Experiment(s)")
        print("          dc - Diffraction Centroids (DEPRECATED)")
        print("")
        print("          gui - GUI Launcher")
        print("          test_global - Run Global Tests")
        print("          test_impl - Run Detailed Implementation Tests")
        print("          test_env - Run Environment Tests")
        print("          test_gpu - Run GPU Testing Module")
        print("")
        print("For example,")

        print("\t$ musclex xv image.tif")
        print("\t$ musclex xv --file stack.h5 --frame 17")
        print("\t$ musclex eq")
        print("\t$ musclex eq -h -i test.tif -s config.json")
        print("")
        print("** Musclex headless arguments (works for eq, di, qf and pt):")
        print(
            "    $ musclex eq|di|qf|pt -h -i|-f <file.tif|testfolder> [-s config.json] [-d] [-o output_dir]"
        )
        print("arguments:")
        print("-f <foldername> or -i <filename>")
        print("-d (optional) delete existing cache")
        print("-s (optional) <input setting file>")
        print(
            "-o / --output-dir (optional) <output directory for results, cache, and settings>"
        )
        print("")
        print(
            "Note: To generate the setting file, use the interactive muclex, set parameter in it, then select save the current settings. \nThis will create the necessary setting file. If a setting file is not provided, default settings will be used"
        )
        print(
            "Note: If a hdf file does not exist, the program will use the default file. You can generate a hdf step size file using the interactive version (set step size, click ok, the file will be automaticly saved)"
        )
        print("")
        print("More details : https://musclex.readthedocs.io")
        print(
            "Submit Feedback or issues : https://www.github.com/biocatiit/musclex/issues\n\n"
        )


if __name__ == "__main__":
    import multiprocessing

    multiprocessing.freeze_support()
    main(sys.argv)
