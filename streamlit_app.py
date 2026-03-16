from __future__ import annotations

import os
import re
import tempfile
from pathlib import Path

import pandas as pd
import streamlit as st

import rle_engine


def _safe_filename(name: str) -> str:
    name = os.path.basename(name).strip()
    name = re.sub(r"[^A-Za-z0-9._-]+", "_", name)
    return name or "file"


def _make_updated_dbf_name(original_name: str) -> str:
    base = Path(original_name).name
    stem = Path(base).stem
    return f"{stem}_UPDATED.DBF"


st.set_page_config(page_title="RLE", layout="centered")
st.title("RLE (BA6) – Temporary Web App")

st.markdown(
    """
Upload:
- **Lower Exam Excel file(s)** (multiple)
- **MRK DBF file** (and optional `.FPT/.DBT` memo file if your DBF uses one)
"""
)

excel_uploads = st.file_uploader(
    "Lower Exam Excel Files (Multi)",
    type=["xlsx", "xls"],
    accept_multiple_files=True,
)

dbf_uploads = st.file_uploader(
    "MRK DBF File (and optional memo file)",
    type=["dbf", "fpt", "dbt"],
    accept_multiple_files=True,
)

run = st.button("SYNC & PROCESS ALL", type="primary", use_container_width=True)

if run:
    if not excel_uploads:
        st.warning("Upload at least one Excel file.")
        st.stop()
    if not dbf_uploads:
        st.warning("Upload the DBF file.")
        st.stop()

    dbf_candidates = [f for f in dbf_uploads if f.name.lower().endswith(".dbf")]
    if len(dbf_candidates) != 1:
        st.error("Please upload exactly 1 `.DBF` file (and optional `.FPT/.DBT`).")
        st.stop()

    status_box = st.empty()

    def status(message: str) -> None:
        status_box.info(f"Status: {message}")

    with tempfile.TemporaryDirectory(prefix="rle_") as tmpdir:
        tmp = Path(tmpdir)

        excel_paths: list[str] = []
        for uploaded in excel_uploads:
            dst = tmp / _safe_filename(uploaded.name)
            dst.write_bytes(uploaded.getbuffer())
            excel_paths.append(str(dst))

        for uploaded in dbf_uploads:
            dst = tmp / _safe_filename(uploaded.name)
            dst.write_bytes(uploaded.getbuffer())

        dbf_name = dbf_candidates[0].name
        dbf_path = str(tmp / _safe_filename(dbf_name))

        try:
            tracking_report, report_path = rle_engine.run_production_process(
                excel_paths, dbf_path, status_callback=status
            )
        except Exception as exc:
            st.error(str(exc))
            st.stop()

        updated_dbf_bytes = Path(dbf_path).read_bytes()
        report_bytes = Path(report_path).read_bytes()

        st.success(f"Done. Synced Records: {len(tracking_report)}")

        if tracking_report:
            st.dataframe(pd.DataFrame(tracking_report), use_container_width=True)

        col1, col2 = st.columns(2)
        with col1:
            st.download_button(
                "Download Updated DBF",
                data=updated_dbf_bytes,
                file_name=_make_updated_dbf_name(dbf_name),
                mime="application/octet-stream",
                use_container_width=True,
            )
        with col2:
            st.download_button(
                "Download Audit Report (XLSX)",
                data=report_bytes,
                file_name="Production_Audit_Report.xlsx",
                mime="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
                use_container_width=True,
            )

