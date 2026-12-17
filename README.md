# 下雨天，臺北捷運運量少了多少？

本專題以 2021–2025 年共 1,826 天的資料，比較辦公日與放假日的有雨日和無雨日運量。控制年月與星期幾後，辦公日有雨日平均少 38,435 人次，放假日少 83,317 人次。兩種日別的差距在完整期間較明確，在近三年分析的區間跨過 0。

## 檔案配置

- `01_raw/`：北捷 60 份月檔、日雨量和辦公日曆。
- `02_analysis/`：供 R 使用的 `Taipei_MRT_Daily_2021_2025.csv` 及分析輸出。
- `python程式碼/05_MRT_Rebuild.py`：重建資料並與 R 分析輸入比對。
- `r程式碼/`：五支 R 分析腳本。
- `docs/`：`SKILL.md`、AI 使用紀錄、資料字典與測試證據。

## 重跑

1. 開啟專題根目錄，在 PowerShell 執行 `py "python程式碼/05_MRT_Rebuild.py"`。應顯示 60 份月檔、1,826 筆，並產出 `02_analysis/Taipei_MRT_Daily_Rebuilt.csv`。
2. 在同一個 RStudio 工作階段依下表順序開啟程式並按 Source。跳出選檔視窗時，選 `02_analysis/Taipei_MRT_Daily_2021_2025.csv`。第 2 支接續第 1 支建立的物件。
3. 正常與重複日期測試見 `docs/SKILL.md` 及 `docs/MRT_AI_Skill_Usage.md`。異常案例使用測試副本。

| R 腳本 | 預期輸出 |
|---|---|
| `r程式碼/01_MRT_Baseline.R` | `MRT_Baseline_Summary.csv` |
| `r程式碼/02_MRT_Rain_Gap_Plot.R` | `MRT_Rain_Gap.png` |
| `r程式碼/03_MRT_Bootstrap_CI.R` | `MRT_Bootstrap_CI.csv` |
| `r程式碼/04_MRT_Sensitivity.R` | `MRT_Sensitivity.csv` |
| `r程式碼/05_MRT_Adjusted_Analysis.R` | `MRT_Adjusted_Results.csv` |

## 環境與版本

Python 重建及目前的 R 分析程式使用標準函式庫及 base R。交件前補入實跑的 R/Python 版本、R sessionInfo()、環境設定檔、固定 commit SHA 或 tag，以及組外同學重跑紀錄。

## 資料與報告

- [臺北捷運全系統旅運量統計](https://data.gov.tw/dataset/128641)
- [臺北市水利處歷史日雨量](https://data.gov.tw/dataset/160487)
- [政府行政機關辦公日曆表](https://data.gov.tw/dataset/123662)
- [專題報告](https://docs.google.com/document/d/1EZJheGjIgjQPrtvVta6fZCKVyUhcyucWwVr_mTvVjfA/edit)
