#!/usr/bin/env python3
"""Build the final n=4,184 PBICR-2022 analytic cohort."""

from __future__ import annotations

import csv
import re
from datetime import date, datetime, timedelta
from pathlib import Path

from openpyxl import load_workbook


ROOT = Path(__file__).resolve().parent
RAW = ROOT / "data" / "总数据30505.xlsx"
WORK = ROOT / "work"
RESULTS = ROOT / "results"
EPOCH = datetime(1899, 12, 30)


def text(value) -> str:
    return "" if value is None else str(value).strip()


def birth_year(value) -> int | None:
    if isinstance(value, datetime):
        serial = (value - EPOCH).days
    elif isinstance(value, date):
        serial = (datetime(value.year, value.month, value.day) - EPOCH).days
    elif isinstance(value, (int, float)):
        serial = int(value)
    else:
        return None
    # Some respondents entered a four-digit year into a date-formatted cell.
    if 1900 <= serial <= 2010:
        return serial
    return (EPOCH + timedelta(days=serial)).year


def leading_hour(value: str) -> int | None:
    match = re.match(r"^(\d+)", value)
    return int(match.group(1)) if match else None


WORK.mkdir(parents=True, exist_ok=True)
RESULTS.mkdir(parents=True, exist_ok=True)
(ROOT / "outputs").mkdir(parents=True, exist_ok=True)
(ROOT / "outputs" / "sensitivity_excluding_eq5d").mkdir(parents=True, exist_ok=True)

wb = load_workbook(RAW, read_only=True, data_only=True)
ws = wb["Sheet1"]

selected: list[str] = []
excluded: list[dict[str, object]] = []
flow = [
    {"stage": 0, "description": "PBICR-2022 questionnaires", "excluded": 0, "remaining": 0},
    {"stage": 1, "description": "Aged <60 years in 2022", "excluded": 0, "remaining": 0},
    {"stage": 2, "description": "Alzheimer's disease or dementia", "excluded": 0, "remaining": 0},
    {"stage": 3, "description": "Bedtime or rise time recorded as none", "excluded": 0, "remaining": 0},
    {"stage": 4, "description": "Bedtime = rise time", "excluded": 0, "remaining": 0},
    {"stage": 5, "description": "Reported sleep duration > time in bed", "excluded": 0, "remaining": 0},
    {"stage": 6, "description": "Contradictory chronic-disease response", "excluded": 0, "remaining": 0},
    {"stage": 7, "description": "Child-count response skipped", "excluded": 0, "remaining": 0},
]


def exclude(stage: int, reason: str, original_id: str) -> None:
    flow[stage]["excluded"] += 1
    excluded.append(
        {
            "original_id": original_id,
            "exclusion_stage": stage,
            "exclusion_reason": reason,
        }
    )


for row in ws.iter_rows(min_row=2, values_only=True):
    original_id = text(row[0])
    flow[0]["remaining"] += 1
    by = birth_year(row[314])
    if by is None or 2022 - by < 60:
        exclude(1, "Aged <60 years in 2022", original_id)
        continue

    chronic = text(row[33])
    if "阿尔茨海默" in chronic or "老年痴呆" in chronic:
        exclude(2, "Alzheimer's disease or dementia", original_id)
        continue

    bedtime = leading_hour(text(row[232]))
    rise_time = leading_hour(text(row[233]))
    if bedtime is None or rise_time is None:
        exclude(3, "Bedtime or rise time recorded as none", original_id)
        continue

    bed_norm = 0 if bedtime in (12, 24) else (bedtime + 12 if 5 <= bedtime <= 11 else bedtime)
    rise_norm = 0 if rise_time == 24 else rise_time
    hours_in_bed = (rise_norm - bed_norm) % 24
    if hours_in_bed == 0:
        hours_in_bed = 24
    if hours_in_bed == 24:
        exclude(4, "Bedtime = rise time", original_id)
        continue

    duration = text(row[235])
    if duration.startswith("＜5"):
        duration_lower = 0
    elif duration.startswith("5-6"):
        duration_lower = 5
    elif duration.startswith("6-7"):
        duration_lower = 6
    elif duration.startswith("＞7"):
        duration_lower = 7
    else:
        duration_lower = 0
    if duration_lower > hours_in_bed:
        exclude(5, "Reported sleep duration > time in bed", original_id)
        continue

    disease_parts = [part.strip() for part in chronic.split("┋") if part.strip()]
    if "无" in disease_parts and any(part != "无" for part in disease_parts):
        exclude(6, "Contradictory chronic-disease response", original_id)
        continue

    if text(row[73]) == "(跳过)":
        exclude(7, "Child-count response skipped", original_id)
        continue

    selected.append(original_id)

# Reconstruct remaining counts after each sequential step.
remaining = flow[0]["remaining"]
for stage in flow:
    remaining -= int(stage["excluded"])
    stage["remaining"] = remaining if stage["stage"] else flow[0]["remaining"]

with (WORK / "selected_ids_4184.csv").open("w", newline="", encoding="utf-8") as handle:
    writer = csv.writer(handle)
    writer.writerow(["original_id"])
    writer.writerows([[value] for value in selected])

with (RESULTS / "flow_30505_to_4184.csv").open("w", newline="", encoding="utf-8") as handle:
    writer = csv.DictWriter(handle, fieldnames=["stage", "description", "excluded", "remaining"])
    writer.writeheader()
    writer.writerows(flow)

with (RESULTS / "excluded_records_30505_to_4184.csv").open("w", newline="", encoding="utf-8") as handle:
    writer = csv.DictWriter(handle, fieldnames=["original_id", "exclusion_stage", "exclusion_reason"])
    writer.writeheader()
    writer.writerows(excluded)

print(f"Selected: {len(selected)}")
for stage in flow:
    print(stage)
