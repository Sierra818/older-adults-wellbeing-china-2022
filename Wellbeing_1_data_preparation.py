#!/usr/bin/env python3
"""Screen the PBICR-2022 raw workbook to the 4,087-person cohort."""
from __future__ import annotations

import os

# =============================================================================
# Section 1: build_4087_cohort.py
# =============================================================================
import csv
import datetime as dt
import re
import xml.etree.ElementTree as ET
import zipfile
from pathlib import Path


ROOT = Path(os.environ.get("WELLBEING_PROJECT_DIR", Path(__file__).resolve().parent))
DATA_DIR = Path(os.environ.get("WELLBEING_DATA_DIR", ROOT / "data"))
RAW = DATA_DIR / "总数据30505.xlsx"
WORK = ROOT / "work"
OUTPUTS = ROOT / "results"
NS = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"


def colnum(ref: str) -> int:
    value = 0
    for ch in re.match(r"[A-Z]+", ref).group():
        value = value * 26 + ord(ch) - 64
    return value


def number(value) -> int | None:
    text = str(value).strip()
    if text == "(跳过)":
        return 0
    if text == "≥3":
        return 3
    match = re.search(r"\d+", text)
    return int(match.group()) if match else None


def reason(rule: str, age: int, v: dict[int, str]) -> bool:
    chronic = str(v.get(34, ""))
    parts = [x.strip() for x in chronic.split("┋") if x.strip()]
    family = str(v.get(63, ""))
    marital = str(v.get(66, ""))
    married = marital.startswith("已婚")

    if rule == "age_information_inconsistent":
        return age > 100 and not str(v.get(12, "")).startswith("60岁及以上")
    if rule == "alzheimer_disease_or_dementia":
        return "阿尔茨海默" in chronic or "老年痴呆" in chronic
    if rule == "marital_status_family_type_conflict":
        if ("夫妻家庭" in family or "丁克家庭" in family) and not married:
            return True
        if ("单身家庭" in family or "单亲家庭" in family) and married:
            return True
        return False
    if rule == "coresident_children_exceed_total":
        total = number(v.get(74))
        coresident = number(v.get(79))
        return (
            total is not None
            and coresident is not None
            and coresident > total
        )
    if rule == "child_age_not_below_parent_age":
        total = number(v.get(74))
        if total is None or total <= 0:
            return False
        return any(
            child_age is not None and child_age >= age
            for child_age in [number(v.get(80)), number(v.get(81))]
        )
    if rule == "ambiguous_chronic_disease_response":
        return any(x == "无" for x in parts) and any(x != "无" for x in parts)
    if rule == "sleep_time_missing_or_uncomputable":
        return (
            str(v.get(233, "")).strip() == "无"
            or str(v.get(234, "")).strip() == "无"
        )
    if rule == "children_missing_or_unclassifiable":
        return str(v.get(74, "")).strip() == "(跳过)"
    raise ValueError(rule)


def main() -> None:
    base = dt.date(1899, 12, 30)
    wanted = {
        1, 12, 34, 63, 66, 74, 79, 80, 81, 233, 234, 315,
    }
    rows = []

    with zipfile.ZipFile(RAW) as archive:
        strings = [
            "".join(node.text or "" for node in item.iter(NS + "t"))
            for item in ET.fromstring(archive.read("xl/sharedStrings.xml")).findall(
                NS + "si"
            )
        ]
        with archive.open("xl/worksheets/sheet1.xml") as sheet:
            for _, element in ET.iterparse(sheet, events=("end",)):
                if element.tag != NS + "row":
                    continue
                row_number = int(element.get("r"))
                values: dict[int, str] = {}
                for cell in element.findall(NS + "c"):
                    ref = cell.get("r")
                    if not ref:
                        continue
                    index = colnum(ref)
                    if index not in wanted:
                        continue
                    value_node = cell.find(NS + "v")
                    if value_node is None:
                        value = ""
                    elif cell.get("t") == "s":
                        value = strings[int(value_node.text)]
                    else:
                        value = value_node.text or ""
                    values[index] = value

                if row_number > 1:
                    original_id = str(values.get(1, ""))
                    dob = base + dt.timedelta(days=float(values[315]))
                    age = 2022 - dob.year
                    rows.append((original_id, age, values))
                element.clear()

    steps = [
        ("age_information_inconsistent", "Internally inconsistent age information"),
        (
            "alzheimer_disease_or_dementia",
            "Alzheimer's disease or dementia",
        ),
        (
            "marital_status_family_type_conflict",
            "Marital status contradicted family type",
        ),
        (
            "coresident_children_exceed_total",
            "Co-resident children exceeded total number of children",
        ),
        (
            "child_age_not_below_parent_age",
            "Reported child's age was not below respondent's age",
        ),
        (
            "ambiguous_chronic_disease_response",
            "Chronic-disease response included both none and specific diseases",
        ),
        (
            "sleep_time_missing_or_uncomputable",
            "Bedtime or wake time missing or uncomputable",
        ),
        (
            "children_missing_or_unclassifiable",
            "Number of children missing or unclassifiable",
        ),
    ]

    flow = [
        {
            "stage": 0,
            "description": "PBICR-2022 questionnaires collected",
            "excluded": "",
            "remaining": len(rows),
        }
    ]
    remaining = []
    excluded_records = []

    # Age eligibility is the first exclusion step.
    age_ineligible = [row for row in rows if row[1] < 60]
    remaining = [row for row in rows if row[1] >= 60]
    flow.append(
        {
            "stage": 1,
            "description": "Aged <60 years in 2022",
            "excluded": len(age_ineligible),
            "remaining": len(remaining),
        }
    )
    for original_id, age, _ in age_ineligible:
        excluded_records.append(
            {
                "original_id": original_id,
                "age_2022": age,
                "exclusion_stage": 1,
                "exclusion_reason": "Aged <60 years in 2022",
            }
        )

    for stage, (rule, description) in enumerate(steps, start=2):
        removed = []
        kept = []
        for row in remaining:
            if reason(rule, row[1], row[2]):
                removed.append(row)
            else:
                kept.append(row)
        remaining = kept
        flow.append(
            {
                "stage": stage,
                "description": description,
                "excluded": len(removed),
                "remaining": len(remaining),
            }
        )
        for original_id, age, _ in removed:
            excluded_records.append(
                {
                    "original_id": original_id,
                    "age_2022": age,
                    "exclusion_stage": stage,
                    "exclusion_reason": description,
                }
            )

    WORK.mkdir(parents=True, exist_ok=True)
    OUTPUTS.mkdir(parents=True, exist_ok=True)
    with (WORK / "selected_ids_4087.csv").open(
        "w", newline="", encoding="utf-8"
    ) as handle:
        writer = csv.writer(handle)
        writer.writerow(["original_id"])
        writer.writerows([[row[0]] for row in remaining])
    with (OUTPUTS / "screening_flow_4087.csv").open(
        "w", newline="", encoding="utf-8-sig"
    ) as handle:
        writer = csv.DictWriter(handle, fieldnames=list(flow[0]))
        writer.writeheader()
        writer.writerows(flow)
    with (OUTPUTS / "excluded_records_30505_to_4087.csv").open(
        "w", newline="", encoding="utf-8-sig"
    ) as handle:
        writer = csv.DictWriter(handle, fieldnames=list(excluded_records[0]))
        writer.writeheader()
        writer.writerows(excluded_records)

    print("Final n:", len(remaining))
    for row in flow:
        print(row)


if __name__ == "__main__":
    main()
