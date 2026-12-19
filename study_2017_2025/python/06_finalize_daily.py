# 06_finalize_daily.py
# 新版主研究：下雨了，你還搭捷運嗎？
# 完成 Python 資料工程，產出供 R 使用的 3,287 天研究資料。
# 不使用各站 OD，不下載新資料，不刪除原始資料，不插補真實缺測。

from pathlib import Path
import sys
import pandas as pd

START = "2017-01-01"
END = "2025-12-31"
EXPECTED_DAYS = 3287
DATES = pd.date_range(START, END)
TITLE = "下雨了，你還搭捷運嗎？"
DAILY_COLUMNS = ["Date", "Passengers", "Year", "Month", "Day", "Weekday",
                 "IsHoliday", "DayType", "Season", "WeatherStationID", "RainTrace",
                 "RainDay", "RainGE1", "RainMM_LowerBound", "RainHours", "TempMeanC",
                 "TempMaxC", "WindMeanMS", "SunshineHours", "PressureHPa"]
CALENDAR_COLUMNS = ["Year", "Month", "Day", "Weekday", "IsHoliday", "DayType", "Season"]
WEATHER_MAP = {
    "PrecipitationDuration.Total": "RainHours",
    "AirTemperature.Mean": "TempMeanC",
    "AirTemperature.Maximum": "TempMaxC",
    "WindSpeed.Mean": "WindMeanMS",
    "SunshineDuration.Total": "SunshineHours",
    "StationPressure.Mean": "PressureHPa"
}
FLAG_MAP = {
    "Precipitation.Accumulationf": "RainSourceFlag",
    "AirTemperature.Meanf": "TempMeanSourceFlag",
    "WindSpeed.Meanf": "WindSourceFlag",
    "SunshineDuration.Totalf": "SunshineSourceFlag",
    "StationPressure.Meanf": "PressureSourceFlag"
}
RAIN_ORDER = ["NoRain", "Trace", "Light", "Moderate", "Higher"]
RAIN_LABELS = {
    "NoRain": "無雨（沒有雨跡且記錄雨量為0）",
    "Trace": "雨跡（微量，精確雨量未知）",
    "Light": "小雨（有測量且0<雨量<10mm）",
    "Moderate": "中雨（10<=雨量<30mm）",
    "Higher": "較強降雨（雨量>=30mm）"
}
SEASON_MAP = {
    1:"Winter", 2:"Winter", 3:"Spring", 4:"Spring", 5:"Spring", 6:"Summer",
    7:"Summer", 8:"Summer", 9:"Autumn", 10:"Autumn", 11:"Autumn", 12:"Winter"
}

def require(ok, message):
    if not ok:
        raise ValueError(message)

def read(path):
    for enc in ("utf-8-sig", "cp950"):
        try:
            return pd.read_csv(path, encoding=enc)
        except UnicodeDecodeError:
            continue
    raise ValueError(f"無法讀取 CSV：{path}")

def check_columns(df, cols, label):
    missing = sorted(set(cols) - set(df.columns))
    require(not missing, f"{label} 缺少欄位：{missing}")

def date_table(df, date_col, label):
    check_columns(df, [date_col], label)
    df = df.rename(columns={date_col: "Date"}).copy()
    df["Date"] = pd.to_datetime(df["Date"], format="%Y-%m-%d", errors="raise")
    require(df["Date"].notna().all(), f"{label} 日期存在缺失")
    require(not df["Date"].duplicated().any(), f"{label} 存在重複日期")
    actual = pd.DatetimeIndex(df["Date"])
    missing = DATES.difference(actual)
    extra = actual.difference(DATES)
    require(len(df) == EXPECTED_DAYS and not len(missing) and not len(extra),
        f"{label} 日期不符：缺少{len(missing)}天，多出{len(extra)}天。"
        f"缺少示例：{missing[:5].tolist()}；多出示例：{extra[:5].tolist()}")
    return df.sort_values("Date").reset_index(drop=True)

def number(series, name):
    s = pd.to_numeric(series, errors="coerce")
    require(s.notna().all() and s.abs().lt(float("inf")).all(),
            f"{name} 含無法辨識數值或缺失")
    return s

def equal_num(a, b, label):
    require(number(a, label).sub(number(b, label)).abs().le(1e-8).all(),
            f"來源數值與05不一致：{label}")

def prepare(daily_file, weather_file, calendar_file, output):
    # 1. 驗證正式日期及 05 是否與前一階段輸出一致
    d = date_table(read(daily_file), "Date", "05每日研究資料")
    check_columns(d, DAILY_COLUMNS, "05")
    d = d[DAILY_COLUMNS].copy()
    require(not d.isna().any().any(), "05正式分析表含缺失值")
    w = date_table(read(weather_file), "DataDate", "原始每日氣象")
    c = date_table(read(calendar_file), "Date", "整理後辦公日曆")

    p = number(d["Passengers"], "Passengers")
    require(p.gt(0).all() and p.mod(1).eq(0).all(), "運量存在非正整數")
    d["Passengers"] = p.astype("int64")
    check_columns(c, CALENDAR_COLUMNS, "辦公日曆")
    for col in CALENDAR_COLUMNS:
        require(d[col].astype(str).eq(c[col].astype(str)).all(),
                f"辦公日曆與05不一致：{col}")
    require(d["Year"].eq(d.Date.dt.year).all(), "年份與日期不符")
    require(d["Month"].eq(d.Date.dt.month).all(), "月份與日期不符")
    require(d["Day"].eq(d.Date.dt.day).all(), "日期欄位不符")
    day_number = d.Date.dt.day_of_week + 1  # 使用新版 pandas 的正式名稱
    week = "星期" + day_number.map(dict(enumerate("一二三四五六日", start=1)))
    require(d["Weekday"].eq(week).all(), "星期與日期不符")
    require(d["IsHoliday"].isin([0, 1]).all(), "假日標記不符")
    require(d["DayType"].eq(d["IsHoliday"].map({0:"Workday", 1:"Holiday"})).all(),
            "工作日分類不符")
    require(d["Season"].eq(d["Month"].map(SEASON_MAP)).all(), "季節分類不符")

    # 2. 驗證原始氣象值及雨跡定義
    check_columns(w, ["StationID", "Precipitation.Accumulation", *WEATHER_MAP, *FLAG_MAP],
                  "原始氣象資料")
    require(number(w.StationID, "StationID").eq(466920).all(), "不是臺北測站466920")
    require(number(d.WeatherStationID, "WeatherStationID").eq(466920).all(), "05測站非466920")
    rain = number(w["Precipitation.Accumulation"], "原始雨量")
    trace = rain.isin([-9.8, -9998])
    require((rain.ge(0) | trace).all(), "每日雨量存在非雨跡的無效數值")
    equal_num(d.RainTrace, trace.astype(int), "RainTrace")
    equal_num(d.RainDay, (rain.gt(0) | trace).astype(int), "RainDay")
    equal_num(d.RainGE1, rain.ge(1).astype(int), "RainGE1")
    equal_num(d.RainMM_LowerBound, rain.where(~trace, 0), "RainMM_LowerBound")
    for raw_col, clean_col in WEATHER_MAP.items():
        equal_num(d[clean_col], w[raw_col], clean_col)
    require(d.RainHours.between(0,24).all(), "降雨時數超出0至24")
    require(d.SunshineHours.between(0,24).all(), "日照時數超出0至24")
    require(d.TempMeanC.between(-20,60).all() and d.TempMaxC.between(-20,60).all(),
            "氣溫超出合理檢查範圍")
    require(d.TempMaxC.ge(d.TempMeanC).all(), "最高氣溫低於平均氣溫")
    require(d.WindMeanMS.ge(0).all(), "風速為負值")
    require(d.PressureHPa.between(800,1100).all(), "氣壓超出合理檢查範圍")

    # 3. 新增研究用變數（固定分組，不依統計顯著性調整門檻）
    measure = d.RainMM_LowerBound
    d["RainGroup"] = "NoRain"
    d.loc[d.RainTrace.eq(1), "RainGroup"] = "Trace"
    d.loc[measure.gt(0) & measure.lt(10), "RainGroup"] = "Light"
    d.loc[measure.ge(10) & measure.lt(30), "RainGroup"] = "Moderate"
    d.loc[measure.ge(30), "RainGroup"] = "Higher"
    require(d["RainGroup"].eq("NoRain").eq(d.RainDay.eq(0)).all(), "降雨分組不一致")
    d["RainGroupOrder"] = d["RainGroup"].map({name: i for i, name in enumerate(RAIN_ORDER)})
    d["Period"] = "2017-2019"
    d.loc[d.Year.between(2020, 2022), "Period"] = "2020-2022"
    d.loc[d.Year.between(2023, 2025), "Period"] = "2023-2025"
    # 期間是操作性分析分類，不代表疫情措施在三年內完全相同。
    d["Exclude2020to2022"] = (~d.Year.between(2020, 2022)).astype(int)
    d["Recent2023to2025"] = d.Year.ge(2023).astype(int)
    d["WeekdayNumber"] = day_number.astype(int)
    d["TimeIndex"] = (d.Date - pd.Timestamp(START)).dt.days.astype(int) + 1
    d["YearMonth"] = d.Date.dt.strftime("%Y-%m")

    # 4. 保留來源旗標。非零不等於故障，不將旗標解釋為確定錯誤。
    # 核心模型的敏感度分析可額外剔除 Rain / TempMean 非零旗標的日期；
    # 全期間主表不刪任何日期。日照旗標10整段一致，意義待核對。
    for raw_col, clean_col in FLAG_MAP.items():
        flags = number(w[raw_col], raw_col)
        require(flags.mod(1).eq(0).all(), f"來源旗標不是整數：{raw_col}")
        d[clean_col] = flags.astype(int)
    d["CoreFlagReview"] = (d.RainSourceFlag.ne(0) | d.TempMeanSourceFlag.ne(0)).astype(int)

    # 5. 正式資料最後檢查，所有欄位不得缺失
    require(len(d) == EXPECTED_DAYS and not d["Date"].duplicated().any(),
            "輸出日期不完整或重複")
    require(not d.isna().any().any(), f"最終表有缺失：{d.isna().sum().to_dict()}")
    count_by_group = d.groupby(["RainGroup", "DayType"], as_index=False).size()
    require(len(count_by_group) == 10 and count_by_group["size"].gt(0).all(),
            "雨量分組與工作日分類有空組，須重查")
    seasons = pd.crosstab(d.Season, d.RainDay)
    require(seasons.shape == (4,2) and seasons.gt(0).all().all(), "季節－雨天分類有空組")

    # 6. 資料字典（不包含實際統計估計；正式推論交由R）
    descriptions = {
        "Date": "西元日期（YYYY-MM-DD）",
        "Passengers": "官方全系統每日旅運人次",
        "Year": "年度", "Month": "月份", "Day": "日", "Weekday": "星期中文名稱",
        "IsHoliday": "政府機關辦公日曆：1放假，0工作日",
        "DayType": "Workday工作日、Holiday假日",
        "Season": "Spring春3-5月；Summer夏6-8月；Autumn秋9-11月；Winter冬12-2月",
        "WeatherStationID": "中央氣象署臺北測站466920",
        "RainTrace": "1表示雨跡，0表示非雨跡；雨跡精確雨量未知",
        "RainDay": "1為正雨量或雨跡，0為無雨",
        "RainGE1": "每日累積雨量至少1mm為1，否則為0",
        "RainMM_LowerBound": "日累積雨量mm；雨跡下界為0，不代表沒有降雨",
        "RainHours": "日降雨持續時數", "TempMeanC": "日平均氣溫（攝氏）",
        "TempMaxC": "日最高氣溫（攝氏）", "WindMeanMS": "日平均風速（m/s）",
        "SunshineHours": "日照時數；來源旗標意義待核對，暫不進主要迴歸",
        "PressureHPa": "日平均測站氣壓（hPa）",
        "RainGroup": "研究分組（非官方氣象分級）：" + "；".join(k+"="+v for k,v in RAIN_LABELS.items()),
        "RainGroupOrder": "繪圖用順序：NoRain=0, Trace=1, Light=2, Moderate=3, Higher=4",
        "Period": "分析時段：2017-2019、2020-2022、2023-2025",
        "Exclude2020to2022": "敏感度分析保留旗標：1為2017-2019或2023-2025",
        "Recent2023to2025": "1為2023-2025年，否則0",
        "WeekdayNumber": "星期一=1，星期日=7",
        "TimeIndex": "從2017-01-01起算的連續日序號1至3287",
        "YearMonth": "年月（YYYY-MM）",
        "CoreFlagReview": "雨量或平均氣溫來源旗標非零為1；不等於故障，僅供敏感度檢驗"
    }
    for raw_col, clean_col in FLAG_MAP.items():
        descriptions[clean_col] = f"來源原始旗標 {raw_col}；未自行解釋其含義"
    require(set(d.columns) == set(descriptions), "資料字典和最終欄位不一致")
    dd = pd.DataFrame({"Variable": d.columns, "Description": [descriptions[k] for k in d.columns]})
    summary = (d.groupby(["RainGroup", "RainGroupOrder", "DayType"], as_index=False)
               .size().sort_values(["RainGroupOrder", "DayType"])
               .rename(columns={"size":"Days"}))
    flags_summary = pd.DataFrame([
        {"Field": x, "NonZeroCount": int(d[x].ne(0).sum()),
         "Note":"僅統計來源旗標，不代表缺測"}
        for x in FLAG_MAP.values()
    ])

    # 所有檢查通過才寫入正式結果
    d["Date"] = d.Date.dt.strftime("%Y-%m-%d")
    output.mkdir(parents=True, exist_ok=True)
    outputs = {
        "MRT_Analysis_Ready_2017_2025.csv": d,
        "Data_Dictionary.csv": dd,
        "RainGroup_Sample_Counts.csv": summary,
        "Weather_Flag_Summary.csv": flags_summary
    }
    for name, frame in outputs.items():
        path = output / name
        temp = path.with_suffix(".part")
        frame.to_csv(temp, index=False, encoding="utf-8-sig")
        temp.replace(path)

    report = [
        TITLE, "========== Python 最終資料品質檢查 ==========",
        f"起始日期：{d.Date.min()}", f"結束日期：{d.Date.max()}",
        f"總天數：{len(d)} / {EXPECTED_DAYS}", f"資料欄位數：{len(d.columns)}",
        f"重複日期：{int(d.Date.duplicated().sum())}",
        f"正式分析表缺失值：{int(d.isna().sum().sum())}",
        "05與氣象、辦公日曆逐日交叉比對：通過",
        "全系統運量來源及日期檢查由05執行",
        f"雨天（含雨跡）：{int(d.RainDay.sum())}",
        f"雨跡天數：{int(d.RainTrace.sum())}",
        f"雨量>=1 mm：{int(d.RainGE1.sum())}",
        f"核心氣象旗標非零待核對天數：{int(d.CoreFlagReview.sum())}",
        "原始旗標意義仍待核對，不代表缺測或已核實品質。",
        "濕度、最低氣溫與短時最大雨量含原始缺測代碼，未納入主表。",
        "雨量分組：", summary.to_string(index=False),
        "時間敏感度分組：", d["Period"].value_counts().sort_index().to_string(),
        "注意：通過資料結構與來源一致性檢查，不代表已完成統計推論。"
    ]
    report = "\n".join(report) + "\n"
    (output / "Python_Data_QC.txt").write_text(report, encoding="utf-8-sig")
    print(report)
    print("儲存位置：", output)
    return d

if __name__ == "__main__":
    if len(sys.argv) == 5:
        daily_file, weather_file, calendar_file, output = map(Path, sys.argv[1:])
    else:
        from tkinter import Tk, filedialog
        root = Tk()
        root.withdraw()
        chosen = []
        for title in (
            "第1份：05 的 MRT_Weather_Daily_2017_2025.csv",
            "第2份：02 的 Weather_daily_2017_2025.csv",
            "第3份：03 的 Calendar_daily_2017_2025.csv"
        ):
            file = filedialog.askopenfilename(title=title, filetypes=[("CSV", "*.csv")])
            if not file:
                root.destroy()
                raise SystemExit("未選擇完整檔案，停止執行。")
            chosen.append(Path(file))
        root.destroy()
        daily_file, weather_file, calendar_file = chosen
        output = Path(__file__).resolve().parent / "MRT_Final_Data"
    prepare(daily_file, weather_file, calendar_file, output)
