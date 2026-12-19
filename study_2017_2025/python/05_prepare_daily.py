# 05_prepare_daily.py
# 整理全系統每日運量、臺北測站氣象及政府辦公日曆。
# 只使用 2017-01-01 ～ 2025-12-31，不讀取各站 OD 資料。
import io
import sys
import zipfile
from pathlib import Path

import pandas as pd

START_DATE = "2017-01-01"
END_DATE = "2025-12-31"
EXPECTED_DAYS = 3287
DATES = pd.date_range(START_DATE, END_DATE, freq="D")
STATION_ID = 466920
# 來源：CODiS 符號說明 https://codis.cwa.gov.tw/pdf_data/Readme.pdf
# ASRAD 地面有人站（日資料）：https://asrad.pccu.edu.tw/dbar/digital_data/1-2-%E5%9C%B0%E9%9D%A2%E6%9C%89%E4%BA%BA%E7%AB%99%E6%97%A5%E8%B3%87%E6%96%99/
# -9.8 = trace（有雨跡，雨量未達 0.5 mm），不是負雨量或缺測。
# 不估計實際雨量。RainMM_LowerBound 僅記為區間下界 0，
# 另保留 RainTrace=1 及 RainDay=1；降雨量模型須考慮此不確定性。

def require(condition, message):
    if not condition:
        raise ValueError(message)

def read_csv_bytes(data):
    for enc in ("utf-8-sig", "cp950"):
        try:
            return pd.read_csv(io.BytesIO(data), encoding=enc)
        except UnicodeDecodeError:
            continue
    raise ValueError("CSV 編碼無法辨識")

def read_csv(path):
    return read_csv_bytes(Path(path).read_bytes())

def check_columns(df, required, label):
    missing = sorted(set(required) - set(df.columns))
    require(not missing, f"{label} 缺少欄位：{missing}")

def check_dates(df, label):
    require("Date" in df, f"{label} 缺少 Date")
    require(df["Date"].notna().all(), f"{label} 有日期缺失")
    duplicated = df.loc[df["Date"].duplicated(), "Date"]
    require(duplicated.empty, f"{label} 重複日期：{duplicated.tolist()[:10]}")
    actual = pd.DatetimeIndex(df["Date"])
    missing, extra = DATES.difference(actual), actual.difference(DATES)
    require(len(missing) == len(extra) == 0 and len(df) == EXPECTED_DAYS,
            f"{label} 日期不完整：缺少 {len(missing)} 天 {missing[:10].tolist()}；"
            f"多出 {len(extra)} 天 {extra[:10].tolist()}")
    print(f"{label}：{len(df)} / {EXPECTED_DAYS} 天，日期檢查通過")

def load_system(files):
    collected = []
    for path in files:
        path = Path(path)
        if path.suffix.lower() == ".zip":
            with zipfile.ZipFile(path) as archive:
                members = [n for n in archive.namelist()
                           if n.lower().endswith(".csv") and not n.startswith("__MACOSX/")]
                require(bool(members), f"ZIP 無 CSV：{path.name}")
                for name in members:
                    collected.append(read_csv_bytes(archive.read(name)))
        elif path.suffix.lower() == ".csv":
            collected.append(read_csv(path))
        else:
            raise ValueError(f"不支援的運量檔案：{path.name}")
    require(bool(collected), "未讀取任何運量資料")
    for df in collected:
        check_columns(df, ["西元年", "月", "日", "星期", "人次"], "運量月資料")
    raw = pd.concat(collected, ignore_index=True)
    dates = pd.to_datetime(raw[["西元年", "月", "日"]].rename(
        columns={"西元年": "year", "月": "month", "日": "day"}), errors="raise")
    passengers = pd.to_numeric(raw["人次"], errors="coerce")
    require(passengers.notna().all() and passengers.ge(0).all()
            and passengers.mod(1).eq(0).all(), "運量人次有缺失、負數或非整數")
    weekday = dates.dt.dayofweek.map(dict(enumerate("一二三四五六日")))
    require(raw["星期"].astype(str).str.strip().eq(weekday).all(), "原始運量星期欄位與日期不一致")
    system = pd.DataFrame({"Date": dates, "Passengers": passengers.astype("int64")})
    check_dates(system, "全系統每日運量")
    print("讀取原始月檔數：", len(collected))
    return system

def load_calendar(path):
    df = read_csv(path)
    columns = ["Date", "Year", "Month", "Day", "Weekday", "IsHoliday", "DayType", "Season"]
    check_columns(df, columns, "辦公日曆")
    df = df[columns].copy()
    df["Date"] = pd.to_datetime(df["Date"], format="%Y-%m-%d", errors="raise")
    check_dates(df, "政府辦公日曆")
    require(not df.isna().any().any(), "辦公日曆有缺失值")
    for col, actual in [("Year", df["Date"].dt.year), ("Month", df["Date"].dt.month),
                        ("Day", df["Date"].dt.day)]:
        require(pd.to_numeric(df[col], errors="coerce").eq(actual).all(),
                f"日曆 {col} 與日期不一致")
    week = "星期" + df["Date"].dt.dayofweek.map(dict(enumerate("一二三四五六日")))
    require(df["Weekday"].eq(week).all(), "辦公日曆星期與日期不符")
    require(df["IsHoliday"].isin([0, 1]).all(), "假日標記非 0/1")
    require(df["DayType"].eq(df["IsHoliday"].map({0: "Workday", 1: "Holiday"})).all(),
            "工作日標籤與假日標記不一致")
    season = dict(zip(range(1, 13), ["Winter", "Winter", "Spring", "Spring", "Spring",
                    "Summer", "Summer", "Summer", "Autumn", "Autumn", "Autumn", "Winter"]))
    require(df["Season"].eq(df["Date"].dt.month.map(season)).all(), "季節與月份不符")
    return df

def load_weather(path):
    raw = read_csv(path)
    limits = {
        "PrecipitationDuration.Total": ("RainHours", 0, 24),
        "AirTemperature.Mean": ("TempMeanC", -20, 60),
        "AirTemperature.Maximum": ("TempMaxC", -20, 60),
        "WindSpeed.Mean": ("WindMeanMS", 0, 100),
        "SunshineDuration.Total": ("SunshineHours", 0, 24),
        "StationPressure.Mean": ("PressureHPa", 800, 1100)
    }
    source_rain = "Precipitation.Accumulation"
    check_columns(raw, ["DataDate", "StationID", source_rain, *limits], "氣象")
    dates = pd.to_datetime(raw["DataDate"], format="%Y-%m-%d", errors="raise")
    require(pd.to_numeric(raw["StationID"], errors="coerce").eq(STATION_ID).all(), "氣象測站不是 466920")
    weather = pd.DataFrame({"Date": dates, "WeatherStationID": STATION_ID})
    check_dates(weather, "臺北每日氣象")
    rain = pd.to_numeric(raw[source_rain], errors="coerce")
    trace = rain.eq(-9.8) | rain.eq(-9998)
    require((rain.ge(0) | trace).all(), "每日雨量有非雨跡的缺測／異常值，停止合併")
    weather["RainTrace"] = trace.astype(int)
    weather["RainDay"] = (rain.gt(0) | trace).astype(int)
    weather["RainGE1"] = rain.ge(1).astype(int)
    weather["RainMM_LowerBound"] = rain.where(~trace, 0.0)
    # 僅為數值下界，未假稱雨跡的精確雨量為 0。
    for source, (col, lo, hi) in limits.items():
        s = pd.to_numeric(raw[source], errors="coerce")
        require(s.between(lo, hi).all(),
                f"{col} 有缺測/超出合理檢查範圍：{dates[~s.between(lo,hi)].tolist()[:10]}")
        weather[col] = s

    # 不以插補或刪除日期處理真正缺測的次要變數；
    # 保留原始完整 CSV，並額外輸出異常紀錄，待資料核對。
    audit = []
    optional = {
        "RelativeHumidity.Mean": (0, 100),
        "AirTemperature.Minimum": (-20, 60),
        "Precipitation.SixtyMinutelyMaximum": (0, 1000),
        "Precipitation.TenMinutelyMaximum": (0, 1000)
    }
    for col, (lo, hi) in optional.items():
        if col not in raw:
            audit.append({"Date": "ALL", "Field": col, "RawValue": "",
                          "Issue": "原始欄位不存在，不納入完整資料表"})
            continue
        s = pd.to_numeric(raw[col], errors="coerce")
        valid = s.between(lo, hi)
        if col.startswith("Precipitation."):
            valid = valid | s.isin([-9.8, -9998])
        for i in raw.index[~valid]:
            audit.append({"Date": dates.loc[i].strftime("%Y-%m-%d"),
                          "Field": col, "RawValue": raw.loc[i, col],
                          "Issue": "缺測或異常代碼；欄位暫不納入主表"})
    # 原始品質旗標仍需資料提供方定義；列出非零值的日期以便核對，不自行宣稱其意義。
    for col in [source_rain + "f"] + [s + "f" for s in limits]:
        if col in raw:
            flags = raw[col]
            nonzero = flags.notna() & pd.to_numeric(flags, errors="coerce").ne(0)
            if nonzero.any():
                print(f"原始旗標 {col} 非零：{int(nonzero.sum())} 筆（保留原檔供核對）")
                for i in raw.index[nonzero]:
                    audit.append({"Date": dates.loc[i].strftime("%Y-%m-%d"),
                                  "Field": col, "RawValue": flags.loc[i],
                                  "Issue": "來源旗標非零；意義待核對，未改寫觀測值"})
    print("雨跡天數：", int(trace.sum()))
    report = pd.DataFrame(audit, columns=["Date", "Field", "RawValue", "Issue"])
    return weather, report

def prepare(files, weather_file, calendar_file, output):
    system = load_system(files)
    calendar = load_calendar(calendar_file)
    weather, audit = load_weather(weather_file)

    daily = system.merge(calendar, on="Date", how="outer", validate="one_to_one")
    daily = daily.merge(weather, on="Date", how="outer", validate="one_to_one")
    check_dates(daily, "合併後研究資料")
    require(not daily.isna().any().any(),
            f"合併後缺失值：{daily.isna().sum()[daily.isna().sum()>0].to_dict()}")
    daily = daily.sort_values("Date").reset_index(drop=True)
    daily["Date"] = daily["Date"].dt.strftime("%Y-%m-%d")

    output.mkdir(parents=True, exist_ok=True)
    path = output / "MRT_Weather_Daily_2017_2025.csv"
    tmp = path.with_suffix(".part")
    daily.to_csv(tmp, index=False, encoding="utf-8-sig")
    tmp.replace(path)
    audit.to_csv(output / "Weather_QC_Review.csv", index=False, encoding="utf-8-sig")

    print("\n========== 每日研究資料整理完成 ==========")
    print("起始日期：", daily["Date"].min())
    print("結束日期：", daily["Date"].max())
    print("總天數：", len(daily), "/", EXPECTED_DAYS)
    print("重複日期：", daily["Date"].duplicated().sum())
    print("分析表缺失值：", daily.isna().sum().sum())
    print("欄位數：", len(daily.columns))
    print("降雨日（含雨跡）：", daily["RainDay"].sum())
    print("雨量 >= 1 mm：", daily["RainGE1"].sum())
    print("工作日／假日：\n", daily["DayType"].value_counts().to_string())
    print("核對清單紀錄數：", len(audit))
    print("已儲存：", path)
    print("注意：主表日期完整、數值範圍檢查通過，不表示所有來源旗標均已核實。")

if __name__ == "__main__":
    if len(sys.argv) >= 5:
        # 命令列：python 05_prepare_daily.py 氣象.csv 日曆.csv 輸出資料夾 ZIP1 ZIP2 ...
        weather_file, calendar_file, output = map(Path, sys.argv[1:4])
        files = [Path(f) for f in sys.argv[4:]]
    else:
        from tkinter import Tk, filedialog
        root = Tk()
        root.withdraw()
        files = filedialog.askopenfilenames(
            title="第1步：同時選擇2017至2025的9個全系統旅運量ZIP",
            filetypes=[("ZIP 或 CSV", "*.zip *.csv"), ("全部檔案", "*.*")]
        )
        if not files:
            root.destroy()
            raise SystemExit("未選擇運量檔案")
        weather_file = filedialog.askopenfilename(
            title="第2步：選擇 Weather_daily_2017_2025.csv",
            filetypes=[("CSV", "*.csv")]
        )
        if not weather_file:
            root.destroy()
            raise SystemExit("未選擇氣象資料")
        calendar_file = filedialog.askopenfilename(
            title="第3步：選擇 Calendar_daily_2017_2025.csv",
            filetypes=[("CSV", "*.csv")]
        )
        root.destroy()
        if not calendar_file:
            raise SystemExit("未選擇辦公日曆")
        output = Path(__file__).resolve().parent / "MRT_Daily_Analysis"
    prepare(files, weather_file, calendar_file, output)
