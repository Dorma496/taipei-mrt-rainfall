import calendar
import csv
from datetime import date, timedelta
from decimal import Decimal
from pathlib import Path

root = Path(__file__).resolve().parent.parent
raw = root / "01_raw"
analysis = root / "02_analysis"
first, last = date(2021, 1, 1), date(2025, 12, 31)
days = [first + timedelta(days=i) for i in range((last - first).days + 1)]
months = {day.strftime("%Y%m") for day in days}


def add_unique(data, day, value, source):
    if day in data:
        raise ValueError(f"{source}: duplicate date {day}")
    data[day] = value


ridership = {}
for month in sorted(months):
    path = raw / "mrt" / f"mrt_{month}.csv"
    content = path.read_bytes()
    try:
        decoded = content.decode("utf-8-sig")
    except UnicodeDecodeError:
        decoded = content.decode("cp950")
    for row in csv.DictReader(decoded.splitlines()):
        day = date(*(int(row[key]) for key in ("西元年", "月", "日")))
        riders = int(row["人次"].replace(",", ""))
        if day.strftime("%Y%m") != month or riders <= 0:
            raise ValueError(f"{path.name}: invalid date or ridership on {day}")
        add_unique(ridership, day, riders, path.name)

rain = {}
with (raw / "taipei_daily_rainfall.csv").open(encoding="utf-8-sig", newline="") as file:
    for row in csv.DictReader(file):
        month = row["年月"]
        if row["站名"] != "市政中心" or month not in months:
            continue
        year, month_number = int(month[:4]), int(month[4:])
        for number in range(1, calendar.monthrange(year, month_number)[1] + 1):
            day = date(year, month_number, number)
            amount = Decimal(row[f"{number}日雨量"])
            if not amount.is_finite() or amount < 0:
                raise ValueError(f"Invalid rainfall on {day}: {amount}")
            add_unique(rain, day, amount, "Rainfall")

holiday = {}
with (raw / "government_work_calendar.csv").open(encoding="utf-8-sig", newline="") as file:
    for row in csv.DictReader(file):
        day = date.fromisoformat(row["date"])
        if first <= day <= last:
            if row["isholiday"] not in {"是", "否"}:
                raise ValueError(f"Invalid holiday status on {day}")
            add_unique(holiday, day, int(row["isholiday"] == "是"), "Calendar")

for name, data in (("Ridership", ridership), ("Rainfall", rain)):
    missing = set(days) - data.keys()
    if missing:
        raise ValueError(f"{name}: missing dates {sorted(missing)}")

missing_weekends = [day for day in days if day.weekday() >= 5 and day not in holiday]
if missing_weekends:
    raise ValueError(f"Calendar: missing weekends {missing_weekends}")

# The calendar lists holidays and exceptions. Unlisted weekdays are workdays.
rows = [
    (day.isoformat(), ridership[day], rain[day], int(rain[day] > 0), holiday.get(day, 0))
    for day in days
]
reference = analysis / "Taipei_MRT_Daily_2021_2025.csv"
with reference.open(encoding="utf-8-sig", newline="") as file:
    reference_rows = [
        (r["date"], int(r["ridership"]), Decimal(r["rain_mm"]), int(r["rain_day"]), int(r["holiday"]))
        for r in csv.DictReader(file)
    ]
if rows != reference_rows:
    raise ValueError("Rebuilt data differs from the CSV used for R analysis.")

output = analysis / "Taipei_MRT_Daily_Rebuilt.csv"
with output.open("w", encoding="utf-8-sig", newline="") as file:
    writer = csv.writer(file)
    writer.writerow(["date", "ridership", "rain_mm", "rain_day", "holiday"])
    writer.writerows(rows)

print(f"Verified: {len(months)} monthly files, {len(rows)} daily records.")
print("The rebuilt data matches the R analysis CSV on every date and field.")
print(f"Saved: {output}")
