import pandas as pd

from musclex.csv_manager import EQ_CSVManager


def test_sort_csv_sorts_both_equator_summaries(tmp_path):
    manager = EQ_CSVManager(str(tmp_path))
    for filename in (manager.filename, manager.filename2):
        pd.DataFrame({"Filename": ["second.tif", "first.tif"]}).to_csv(
            filename, index=False
        )

    manager.sortCSV()

    for filename in (manager.filename, manager.filename2):
        dataframe = pd.read_csv(filename)
        assert dataframe["Filename"].tolist() == ["first.tif", "second.tif"]
