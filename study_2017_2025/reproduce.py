from pathlib import Path
import subprocess
import sys
import pandas as pd

root = Path(__file__).resolve().parent
source = root / "data/input"
work = root / "reproduced"
weather = source / "Weather_daily_2017_2025.csv"
calendar = source / "Calendar_daily_2017_2025.csv"
archives = sorted(source.glob("*.zip"))
if len(archives) != 9:
    raise ValueError("需有九份年度運量 ZIP")
subprocess.run([sys.executable, root / "python/05_prepare_daily.py", weather,
                calendar, work, *archives], check=True)
subprocess.run([sys.executable, root / "python/06_finalize_daily.py",
                work / "MRT_Weather_Daily_2017_2025.csv", weather,
                calendar, work], check=True)
name = "MRT_Analysis_Ready_2017_2025.csv"
pd.testing.assert_frame_equal(pd.read_csv(root / "data" / name),
                              pd.read_csv(work / name), check_exact=True)
print("3,287 天、34 欄均與原分析表相同")
