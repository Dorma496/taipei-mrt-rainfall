下雨天，臺北捷運運量少了多少？
本專題以 2021–2025 年共 1,826 天的資料，比較辦公日與放假日的有雨日和無雨日運量。控制年月與星期幾後，辦公日有雨日平均少 38,435 人次，放假日少 83,317 人次。兩種日別的差距在完整期間較明確，在近三年分析的區間跨過 0。
檔案配置
- 01_raw/：北捷 60 份月檔、日雨量和辦公日曆。
- 02_analysis/：供 R 使用的 Taipei_MRT_Daily_2021_2025.csv 及分析輸出。
- python程式碼/05_MRT_Rebuild.py：重建資料並與 R 分析輸入比對。
- r程式碼/：五支 R 分析腳本。
- docs/：SKILL.md、AI 使用紀錄、資料字典與測試證據。
Windows 重跑步驟
1. 下載並解壓縮
1. 在 GitHub 這個專題頁面上，點綠色 Code → Download ZIP。
2. 在 Windows「下載」資料夾對 ZIP 按右鍵，選 解壓縮全部。
3. 開啟解壓縮後的資料夾，直到同一個視窗裡看得到 01_raw、02_analysis、python程式碼 和 r程式碼。接下來都用這份下載的副本。
2. 用 Python 重建資料
1. 留在剛才的檔案總管視窗，按 Ctrl + L 選取上方的路徑列。
2. 輸入 powershell，按 Enter。在跳出的 PowerShell 貼上下面這行，再按 Enter。
py ".\python程式碼\05_MRT_Rebuild.py"
如果 PowerShell 顯示找不到 py，可把指令開頭換成 python 再試。兩個指令都找不到時，請先安裝 Python。

看到 Verified: 60 monthly files, 1826 daily records. 代表重建成功。輸出是 02_analysis/Taipei_MRT_Daily_Rebuilt.csv，程式已核對它與 R 使用的資料逐日、逐欄相同。
3. 用 RStudio 依序跑五支程式
1. 開啟 RStudio，用 File → Open File 打開下載副本內 r程式碼 的第一支程式。
2. 點程式編輯區右上方的 Source，執行整支程式。每支等到下方 Console 再次出現 >，再開下一支。
3. 下表都在同一個 RStudio 工作階段完成。跳出選檔視窗時，一律選下載副本內 02_analysis/Taipei_MRT_Daily_2021_2025.csv。請按照完整檔名選擇，因為同資料夾也會有 Python 新輸出的 Taipei_MRT_Daily_Rebuilt.csv。
順序	在 r程式碼 開啟	按 Source 後	在 02_analysis 產出的檔案
1	01_MRT_Baseline.R	選指定的 CSV	MRT_Baseline_Summary.csv
2	02_MRT_Rain_Gap_Plot.R	直接等圖檔存好。這支會使用第 1 支建立的結果	MRT_Rain_Gap.png
3	03_MRT_Bootstrap_CI.R	選指定的 CSV，等信賴區間跑完	MRT_Bootstrap_CI.csv
4	04_MRT_Sensitivity.R	選指定的 CSV，等三列敏感度分析結果出現。這支可能需要多等一會兒	MRT_Sensitivity.csv
5	05_MRT_Adjusted_Analysis.R	選指定的 CSV，等九列調整後結果出現	MRT_Adjusted_Results.csv
4. 確認結果
- 第 1 支的 Console 應顯示 Data check passed: 1826 days.
- 第 5 支的 2021-2025, rain > 0 mm 結果中，Workday 應為 -38435，Holiday 應為 -83317。
- 重跑紀錄可附上 Python 顯示 Verified 的畫面，以及 02_analysis 產出圖表的畫面。若卡住，請記下程式檔名和 Console 的錯誤訊息。
正常與重複日期測試見 [SKILL.md](docs/SKILL.md) 和 [AI 使用紀錄](docs/MRT_AI_Skill_Usage.md)。異常案例使用測試副本。
環境與版本
Python 重建及目前的 R 分析程式使用標準函式庫及 base R。交件前補入實跑的 R/Python 版本、R sessionInfo()、環境設定檔、固定 commit SHA 或 tag，以及組外同學重跑紀錄。
資料與報告
- 臺北捷運全系統旅運量統計
- 臺北市水利處歷史日雨量
- 政府行政機關辦公日曆表
- 專題報告(https://docs.google.com/document/d/1EZJheGjIgjQPrtvVta6fZCKVyUhcyucWwVr_mTvVjfA/edit)
