# RLE (BA6) - Streamlit App

This project contains:
- `streamlit_app.py`: temporary web UI (Streamlit)
- `rle_engine.py`: core processing logic (Excel -> update DBF -> audit report)
- `BA.py`: old Tkinter UI (still works; uses `rle_engine.py`)

## Local Run (Windows)

From `H:\RLE PROJECT`:

```powershell
python -m venv .venv
.\.venv\Scripts\python -m pip install -r requirements.txt
.\.venv\Scripts\python -m streamlit run streamlit_app.py
```

Then open the URL shown in the terminal (usually `http://localhost:8501`).

## How To Use

1. Upload **Lower Exam Excel file(s)** (multiple allowed)
2. Upload **MRK DBF file** (`.dbf`)
   - If your DBF uses a memo file, upload it too (`.fpt` or `.dbt`) with the same base name
3. Click **SYNC & PROCESS ALL**
4. Download:
   - **Updated DBF**
   - **Production_Audit_Report.xlsx**

Note: In Streamlit mode, your original files are not edited directly. The app processes a temporary copy and then you download the updated DBF.

## Run On Another PC (Same Network)

Run Streamlit like this:

```powershell
.\.venv\Scripts\python -m streamlit run streamlit_app.py --server.address 0.0.0.0 --server.port 8501
```

Open from another PC using:

`http://<YOUR_PC_IP>:8501`

If it doesn't open, allow port `8501` in Windows Firewall.

## Deploy To GitHub + Streamlit (Temporary)

### Step 1: Create a clean folder (recommended)

Do **not** publish student/result files. Create a new folder and copy only these files:
- `streamlit_app.py`
- `rle_engine.py`
- `requirements.txt`
- `README.md`

### Step 2: Push to GitHub

In that clean folder:

```powershell
git init
git add .
git commit -m "RLE streamlit app"
git branch -M main
```

Create an empty repo on GitHub (website), then push:

```powershell
git remote add origin https://github.com/<YOUR_USERNAME>/<YOUR_REPO>.git
git push -u origin main
```

### Step 3: Deploy on Streamlit Community Cloud

1. Go to Streamlit Community Cloud and sign in with GitHub
2. Click **New app**
3. Select your repo + branch (`main`)
4. Set **Main file path** to `streamlit_app.py`
5. Click **Deploy**

After it deploys, open the URL and upload the Excel(s) + DBF to run.

## Notes / Troubleshooting

- DBF limit: if your DBF already has **255 fields**, adding a new `REMARK` column is not possible (DBF limit). In that case the app will still update marks/CGPI, but **remark text may be skipped**.
- Excel parsing expects the same layout as your current report export (the code reads with `header=5` and uses columns like `RESULT Status`, `PRN Number`, `LOWER Course part Term`, `SGPA`).

