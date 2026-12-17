# 重跑環境

| 項目 | 作者實跑環境 |
|---|---|
| 作業系統 | Windows 11 x64（build 26200） |
| R | 4.6.0（ucrt） |
| Python | 3.13.10 |
| R 時區 | Asia/Taipei |

R 的完整執行環境見 `docs/R_sessionInfo.txt`。分析以 base R 完成。R 的交件鎖定檔以專題環境實際產生的 `renv.lock` 為準。

Python 只使用標準函式庫。`requirements.txt` 內只有說明註解，沒有第三方套件。可使用 Python 3.13.10 建立虛擬環境，並以 `python -m pip install -r requirements.txt` 遵循同一套環境建立流程。重跑指令見 `README.md`。
