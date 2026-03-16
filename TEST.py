import pandas as pd
import dbf
import math
import os
from datetime import datetime
import tkinter as tk
from tkinter import filedialog, messagebox

# ==========================================
# 1. FoxPro Logic Translation Engine
# ==========================================

def gphh(mrk):
    """Translates FoxPro 'gphh' function for Grade Letters"""
    if mrk >= 80: return 'O'
    elif mrk >= 70: return 'A+'
    elif mrk >= 60: return 'A'
    elif mrk >= 55: return 'B+'
    elif mrk >= 50: return 'B'
    elif mrk >= 45: return 'C'
    elif mrk >= 40: return 'D'
    else: return 'F'

def gphh1(mrk):
    """Translates FoxPro 'gphh1' function for Grade Points"""
    if mrk >= 80: return 10
    elif mrk >= 70: return 9
    elif mrk >= 60: return 8
    elif mrk >= 55: return 7
    elif mrk >= 50: return 6
    elif mrk >= 45: return 5
    elif mrk >= 40: return 4
    else: return 0

def safe_val(val):
    if val is None: return 0.0
    try:
        return float(val)
    except:
        return 0.0

def process_grading_logic(record):
    """Calculates Semester 6 (TOTGPA) and Final CGPI"""
    sumgpt = 0.0
    sumcet = 0.0
    
    for i in range(1, 11):
        if i <= 5: # Theory/Internal
            total_mark = (
                safe_val(getattr(record, f'P{i}_T')) + safe_val(getattr(record, f'P{i}_T_EX')) +
                safe_val(getattr(record, f'P{i}_T_229')) + safe_val(getattr(record, f'P{i}_T_42')) +
                safe_val(getattr(record, f'P{i}_T_45')) + safe_val(getattr(record, f'P{i}_I')) +
                safe_val(getattr(record, f'P{i}_I_229')) + safe_val(getattr(record, f'P{i}_I_42')) +
                safe_val(getattr(record, f'P{i}_I_45'))
            )
            multiplier = 4.0/3.0
        else: # Practical
            total_mark = (
                safe_val(getattr(record, f'P{i}_P')) + safe_val(getattr(record, f'P{i}_P_229')) +
                safe_val(getattr(record, f'P{i}_P_42')) + safe_val(getattr(record, f'P{i}_P_45'))
            )
            multiplier = 2.0/3.0 if i == 6 else 2.0
            
        gr = gphh(total_mark * multiplier)
        gp = gphh1(total_mark * multiplier)
        setattr(record, f'GR{i}', gr)
        setattr(record, f'GP{i}', gp)
        if gr != 'F':
            sumgpt += (gp * 2) 
            sumcet += 2

    # Update SEM6 (TOTGPA)
    record.TOTCG = sumgpt
    sgpi = round(sumgpt / sumcet, 2) if sumcet > 0 else 0.0
    record.TOTGPA = sgpi
    
    # Final CGPI Formula
    total_gpi = (
        safe_val(record.SEM1_GPI) + safe_val(record.SEM2_GPI) + 
        safe_val(record.SEM3_GPI) + safe_val(record.SEM4_GPI) + 
        safe_val(record.SEM5_GPI) + sgpi + (safe_val(record.TOT_229) / 100.0)
    )
    record.CGPI = round(total_gpi / 6.0, 2)

# ==========================================
# 2. Main Production Logic
# ==========================================

def run_production_process():
    excel_file = excel_path_var.get()
    dbf_file = dbf_path_var.get()

    if not excel_file or not dbf_file:
        messagebox.showwarning("Missing Files", "Select both Excel and DBF files.")
        return

    try:
        # FIX: Separation of widget creation and .config calls
        lbl_status.config(text="Status: Reading Excel Data...", fg="blue")
        root.update()
        
        # Filter only Passed records from lower.xlsx
        df = pd.read_excel(excel_file, header=5)
        df_filtered = df[df['RESULT Status'] == 'P']
        
        prn_data = {}
        for _, row in df_filtered.iterrows():
            prn = str(row.get('PRN Number', '')).strip()
            term = str(row.get('LOWER Course part Term', ''))
            sgpa = safe_val(row.get('SGPA', 0))
            if prn not in prn_data: prn_data[prn] = {}
            if 'Semester I (' in term: prn_data[prn]['SEM1'] = sgpa
            elif 'Semester II (' in term: prn_data[prn]['SEM2'] = sgpa
            elif 'Semester III (' in term: prn_data[prn]['SEM3'] = sgpa
            elif 'Semester IV (' in term: prn_data[prn]['SEM4'] = sgpa
            elif 'Semester V (' in term: prn_data[prn]['SEM5'] = sgpa

        lbl_status.config(text="Status: Updating Records In-Place...", fg="blue")
        root.update()
        
        tracking_report = []
        timestamp = datetime.now().strftime("%d/%m/%Y %H:%M")
        
        with dbf.Table(dbf_file) as table:
            # Resizing to ensure timestamp fits
            table.resize_field('ABC_ADD', 50)
            
            for record in table:
                prn = str(record.PRN).strip()
                if prn in prn_data:
                    data = prn_data[prn]
                    new_added = []
                    
                    with record:
                        # Append marks only if missing (0)
                        for i in range(1, 6):
                            field = f'SEM{i}_GPI'
                            if safe_val(getattr(record, field)) == 0 and f'SEM{i}' in data:
                                setattr(record, field, data[f'SEM{i}'])
                                new_added.append(f"SEM {i}")
                        
                        # Verification of all 5 lower semesters
                        all_present = all([safe_val(getattr(record, f'SEM{i}_GPI')) > 0 for i in range(1, 6)])

                        if all_present:
                            process_grading_logic(record)
                            # Remove "RLE" remark once cleared
                            if str(record.RES).strip() == "RLE":
                                record.RES = ""
                            status_msg = f"RLE CLEARED ON {timestamp}"
                            record.ABC_ADD = status_msg
                            action = "RLE Cleared"
                        elif new_added:
                            sems = ", ".join(new_added)
                            status_msg = f"{sems} ENTERED ON {timestamp}"
                            record.ABC_ADD = status_msg
                            action = f"Partially Updated ({sems})"
                        else:
                            continue 

                    tracking_report.append({
                        "PRN": prn,
                        "Name": str(record.NAME).strip(),
                        "Action": action,
                        "Final_CGPI": record.CGPI if all_present else "Pending",
                        "Time": timestamp
                    })

        report_path = os.path.join(os.path.dirname(dbf_file), "Production_Audit_Report.xlsx")
        pd.DataFrame(tracking_report).to_excel(report_path, index=False)

        lbl_status.config(text="Status: Success!", fg="green")
        messagebox.showinfo("Success", f"Direct Update Complete!\nSynced Records: {len(tracking_report)}\nReport: {report_path}")

    except Exception as e:
        lbl_status.config(text="Status: Error!", fg="red")
        messagebox.showerror("Error", str(e))

# ==========================================
# 3. GUI Setup (Separated widget creation from layout)
# ==========================================

root = tk.Tk()
root.title("University RLE Production Engine v3")
root.geometry("600x250")

excel_path_var, dbf_path_var = tk.StringVar(), tk.StringVar()

tk.Label(root, text="Master RLE Production & Audit Engine", font=("Arial", 12, "bold")).pack(pady=10)
frame = tk.Frame(root)
frame.pack(padx=20)

tk.Label(frame, text="Excel File:").grid(row=0, column=0, sticky="w")
tk.Entry(frame, textvariable=excel_path_var, width=50).grid(row=0, column=1, padx=5)
tk.Button(frame, text="Browse", command=lambda: excel_path_var.set(filedialog.askopenfilename())).grid(row=0, column=2)

tk.Label(frame, text="DBF File:").grid(row=1, column=0, sticky="w", pady=10)
tk.Entry(frame, textvariable=dbf_path_var, width=50).grid(row=1, column=1)
tk.Button(frame, text="Browse", command=lambda: dbf_path_var.set(filedialog.askopenfilename())).grid(row=1, column=2)

# FIX: Separated creation and .pack()
lbl_status = tk.Label(root, text="Status: Ready", font=("Arial", 10, "italic"))
lbl_status.pack()

tk.Button(root, text="SYNC & PROCESS ALL", bg="#006400", fg="white", font=("Arial", 11, "bold"), command=run_production_process).pack(pady=15)

root.mainloop()