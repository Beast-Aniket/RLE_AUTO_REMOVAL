from __future__ import annotations

import os
import re
from collections.abc import Callable, Sequence
from datetime import datetime
from typing import Any

import dbf
import pandas as pd

StatusCallback = Callable[[str], None]


def _emit(status_callback: StatusCallback | None, message: str) -> None:
    if status_callback is not None:
        status_callback(message)


def _get_record_value(record: Any, field: str, default: Any = 0) -> Any:
    try:
        return getattr(record, field)
    except Exception:
        return default


def _set_record_value(record: Any, field: str, value: Any) -> bool:
    try:
        setattr(record, field, value)
    except Exception:
        return False
    return True


def gphh(mrk: float) -> str:
    """Translates FoxPro 'gphh' function for Grade Letters."""
    if mrk >= 80:
        return "O"
    if mrk >= 70:
        return "A+"
    if mrk >= 60:
        return "A"
    if mrk >= 55:
        return "B+"
    if mrk >= 50:
        return "B"
    if mrk >= 45:
        return "C"
    if mrk >= 40:
        return "D"
    return "F"


def gphh1(mrk: float) -> int:
    """Translates FoxPro 'gphh1' function for Grade Points."""
    if mrk >= 80:
        return 10
    if mrk >= 70:
        return 9
    if mrk >= 60:
        return 8
    if mrk >= 55:
        return 7
    if mrk >= 50:
        return 6
    if mrk >= 45:
        return 5
    if mrk >= 40:
        return 4
    return 0


def safe_val(val: Any) -> float:
    if val is None or str(val).strip() == "":
        return 0.0
    try:
        return float(val)
    except Exception:
        return 0.0


def apply_ordinance_5043(record: Any) -> None:
    """Translates FoxPro O5043 logic for BA6 (Saves to CLS_43)."""
    org_sum = sum(
        safe_val(_get_record_value(record, f"P{i}_T_42", 0))
        + safe_val(_get_record_value(record, f"P{i}_T_45", 0))
        + safe_val(_get_record_value(record, f"P{i}_I_42", 0))
        + safe_val(_get_record_value(record, f"P{i}_I_45", 0))
        + safe_val(_get_record_value(record, f"P{i}_44", 0))
        for i in range(1, 7)
    )

    has_cls_43 = _set_record_value(record, "CLS_43", 0.0)

    if org_sum == 0 and has_cls_43:
        cgpi = safe_val(_get_record_value(record, "CGPI", 0.0))
        if 8.04 <= cgpi < 8.14:
            _set_record_value(record, "CLS_43", round(8.14 - cgpi, 2))
        elif 6.66 <= cgpi < 6.76:
            _set_record_value(record, "CLS_43", round(6.76 - cgpi, 2))
        elif 5.97 <= cgpi < 6.07:
            _set_record_value(record, "CLS_43", round(6.07 - cgpi, 2))
        elif 5.28 <= cgpi < 5.38:
            _set_record_value(record, "CLS_43", round(5.38 - cgpi, 2))


def process_grading_logic(record: Any) -> None:
    """BA6 PRG Logic: 6 Subjects, specific credits [4,3,3,3,3,4]."""
    sumgpt = 0.0
    sumcet = 0.0

    credits_map = {1: 4, 2: 3, 3: 3, 4: 3, 5: 3, 6: 4}

    for i in range(1, 7):
        total_mark = (
            safe_val(_get_record_value(record, f"P{i}_T", 0))
            + safe_val(_get_record_value(record, f"P{i}_T_EX", 0))
            + safe_val(_get_record_value(record, f"P{i}_T_229", 0))
            + safe_val(_get_record_value(record, f"P{i}_T_42", 0))
            + safe_val(_get_record_value(record, f"P{i}_T_45", 0))
            + safe_val(_get_record_value(record, f"P{i}_44", 0))
            + safe_val(_get_record_value(record, f"P{i}_I", 0))
            + safe_val(_get_record_value(record, f"P{i}_I_229", 0))
            + safe_val(_get_record_value(record, f"P{i}_I_42", 0))
            + safe_val(_get_record_value(record, f"P{i}_I_45", 0))
        )

        grade = gphh(total_mark)
        grade_points = gphh1(total_mark)

        _set_record_value(record, f"GR{i}", grade)
        _set_record_value(record, f"GP{i}", grade_points)

        credits = credits_map[i]
        if grade != "F":
            sumgpt += grade_points * credits
            sumcet += credits

    _set_record_value(record, "TOTCG", sumgpt)
    sgpi = round(sumgpt / sumcet, 2) if sumcet > 0 else 0.0
    _set_record_value(record, "TOTGPA", sgpi)

    total_gpi = (
        safe_val(_get_record_value(record, "SEM1_GPI", 0))
        + safe_val(_get_record_value(record, "SEM2_GPI", 0))
        + safe_val(_get_record_value(record, "SEM3_GPI", 0))
        + safe_val(_get_record_value(record, "SEM4_GPI", 0))
        + safe_val(_get_record_value(record, "SEM5_GPI", 0))
        + sgpi
        + (safe_val(_get_record_value(record, "TOT_229", 0)) / 100.0)
    )
    _set_record_value(record, "CGPI", round(total_gpi / 6.0, 2))

    apply_ordinance_5043(record)


def _term_to_sem_key(term_upper: str) -> str | None:
    if re.search(r"\bSEM(?:ESTER)? I\b", term_upper):
        return "SEM1"
    if re.search(r"\bSEM(?:ESTER)? II\b", term_upper):
        return "SEM2"
    if re.search(r"\bSEM(?:ESTER)? III\b", term_upper):
        return "SEM3"
    if re.search(r"\bSEM(?:ESTER)? IV\b", term_upper):
        return "SEM4"
    if re.search(r"\bSEM(?:ESTER)? V\b", term_upper):
        return "SEM5"
    return None


def _extract_prn_from_record(record: Any, field_names: Sequence[str]) -> str:
    prn = str(_get_record_value(record, "PRN", "")).strip()
    if prn:
        return prn

    reg_no = str(_get_record_value(record, "REG_NO", "")).strip()
    if reg_no:
        return reg_no

    for field in field_names:
        val = str(_get_record_value(record, field, "")).strip()
        if len(val) == 16 and val.startswith("20") and val.isdigit():
            return val
    return ""


def _truncate(value: str, max_len: int | None) -> str:
    if max_len is None:
        return value
    return value[:max_len]


def run_production_process(
    excel_paths: Sequence[str],
    dbf_file: str,
    *,
    status_callback: StatusCallback | None = None,
    timestamp: str | None = None,
) -> tuple[list[dict[str, Any]], str]:
    excel_paths = [p for p in excel_paths if str(p).strip()]
    if not excel_paths:
        raise ValueError("Select at least one Excel file.")
    if not dbf_file or not str(dbf_file).strip():
        raise ValueError("Select a DBF file.")

    if timestamp is None:
        timestamp = datetime.now().strftime("%d/%m/%Y %H:%M")

    _emit(status_callback, "Reading multiple Excel files...")
    prn_data: dict[str, dict[str, float]] = {}

    for excel_file in excel_paths:
        df = pd.read_excel(excel_file, header=5)
        if "RESULT Status" not in df.columns:
            raise ValueError(
                f"Missing column 'RESULT Status' in Excel file: {os.path.basename(excel_file)}"
            )
        if "PRN Number" not in df.columns:
            raise ValueError(
                f"Missing column 'PRN Number' in Excel file: {os.path.basename(excel_file)}"
            )
        if "LOWER Course part Term" not in df.columns:
            raise ValueError(
                f"Missing column 'LOWER Course part Term' in Excel file: {os.path.basename(excel_file)}"
            )

        df_filtered = df[df["RESULT Status"] == "P"]

        for _, row in df_filtered.iterrows():
            prn = str(row.get("PRN Number", "")).strip()
            term = str(row.get("LOWER Course part Term", "")).upper()
            sgpa = safe_val(row.get("SGPA", 0))

            if not prn or prn == "nan":
                continue

            sem_key = _term_to_sem_key(term)
            if sem_key is None:
                continue

            prn_data.setdefault(prn, {})[sem_key] = sgpa

    _emit(status_callback, "Formatting DBF columns...")
    tracking_report: list[dict[str, Any]] = []

    with dbf.Table(dbf_file) as table:
        field_names_upper = [f.upper() for f in table.field_names]
        table_fields_upper = set(field_names_upper)
        target_remark_col: str | None
        remark_max_len: int | None = None

        if "REMARK" in field_names_upper:
            target_remark_col = "REMARK"
        elif "REM" in field_names_upper:
            target_remark_col = "REM"
        else:
            try:
                table.add_fields("REMARK C(60)")
                target_remark_col = "REMARK"
            except Exception as exc:
                target_remark_col = None
                _emit(
                    status_callback,
                    f"REMARK column not found and could not be added ({exc}). Remark updates will be skipped.",
                )

        if target_remark_col is not None:
            try:
                table.resize_field(target_remark_col, 60)
                remark_max_len = 60
            except Exception:
                try:
                    remark_max_len = table.field_info(target_remark_col).length
                except Exception:
                    remark_max_len = None

        _emit(status_callback, "Updating records in DBF...")
        for record in table:
            prn = _extract_prn_from_record(record, table.field_names)
            if not prn or prn not in prn_data:
                continue

            data = prn_data[prn]
            new_added: list[str] = []
            all_present = False

            with record:
                for i in range(1, 6):
                    field = f"SEM{i}_GPI"
                    if (
                        field.upper() in table_fields_upper
                        and safe_val(_get_record_value(record, field, 0)) == 0
                        and f"SEM{i}" in data
                    ):
                        _set_record_value(record, field, data[f"SEM{i}"])
                        new_added.append(f"SEM {i}")

                all_present = all(
                    (f"SEM{i}_GPI".upper() in table_fields_upper)
                    and safe_val(_get_record_value(record, f"SEM{i}_GPI", 0)) > 0
                    for i in range(1, 6)
                )

                if all_present:
                    process_grading_logic(record)
                    if str(_get_record_value(record, "RES", "")).strip() == "RLE":
                        _set_record_value(record, "RES", "")
                    status_msg = f"RLE CLEARED ON {timestamp}"
                    if target_remark_col is not None:
                        _set_record_value(
                            record,
                            target_remark_col,
                            _truncate(status_msg, remark_max_len),
                        )
                    action = "RLE Cleared"
                elif new_added:
                    sems = ", ".join(new_added)
                    status_msg = f"{sems} ENTERED ON {timestamp}"
                    if target_remark_col is not None:
                        _set_record_value(
                            record,
                            target_remark_col,
                            _truncate(status_msg, remark_max_len),
                        )
                    action = f"Partially Updated ({sems})"
                else:
                    continue

            name = str(_get_record_value(record, "NAME", "")).strip()
            final_cgpi: Any = _get_record_value(record, "CGPI", "") if all_present else "Pending"

            tracking_report.append(
                {
                    "PRN": prn,
                    "Name": name,
                    "Action": action,
                    "Final_CGPI": final_cgpi,
                    "Time": timestamp,
                }
            )

    _emit(status_callback, "Writing audit report...")
    report_path = os.path.join(os.path.dirname(dbf_file), "Production_Audit_Report.xlsx")
    pd.DataFrame(tracking_report).to_excel(report_path, index=False)

    _emit(status_callback, "Done.")
    return tracking_report, report_path
