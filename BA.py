import tkinter as tk
from tkinter import filedialog, messagebox

import rle_engine

def run_production_process():
    excel_files = [p for p in excel_paths_var.get().split(";") if p.strip()]
    dbf_file = dbf_path_var.get().strip()

    if not excel_files or excel_files == [""] or not dbf_file:
        messagebox.showwarning("Missing Files", "Select both Excel and DBF files.")
        return

    try:
        def status(message: str) -> None:
            lbl_status.config(text=f"Status: {message}", fg="blue")
            root.update()

        tracking_report, report_path = rle_engine.run_production_process(
            excel_files, dbf_file, status_callback=status
        )

        lbl_status.config(text="Status: Success!", fg="green")
        messagebox.showinfo("Success", f"Update Complete!\nProcessed {len(excel_files)} Excel files.\nSynced Records: {len(tracking_report)}\nReport: {report_path}")

    except Exception as e:
        lbl_status.config(text="Status: Error!", fg="red")
        messagebox.showerror("Error", str(e))

# ==========================================
# 3. GUI Setup 
# ==========================================

def browse_multiple_excel():
    filepaths = filedialog.askopenfilenames(title="Select Lower Exam Excel Files", filetypes=[("Excel Files", "*.xlsx *.xls")])
    if filepaths:
        excel_paths_var.set(";".join(filepaths))


def main() -> None:
    global root, excel_paths_var, dbf_path_var, lbl_status

    root = tk.Tk()
    root.title("University BA6 RLE Engine")
    root.geometry("650x250")

    excel_paths_var = tk.StringVar()
    dbf_path_var = tk.StringVar()

    tk.Label(root, text="Master BA6 RLE Production Engine", font=("Arial", 12, "bold")).pack(pady=10)
    frame = tk.Frame(root)
    frame.pack(padx=20, fill="x")

    tk.Label(frame, text="Lower Exam Files (Multi):").grid(row=0, column=0, sticky="w")
    tk.Entry(frame, textvariable=excel_paths_var, width=45).grid(row=0, column=1, padx=5)
    tk.Button(frame, text="Browse", command=browse_multiple_excel).grid(row=0, column=2)

    tk.Label(frame, text="MRK DBF File:").grid(row=1, column=0, sticky="w", pady=10)
    tk.Entry(frame, textvariable=dbf_path_var, width=45).grid(row=1, column=1)
    tk.Button(
        frame,
        text="Browse",
        command=lambda: dbf_path_var.set(filedialog.askopenfilename()),
    ).grid(row=1, column=2)

    lbl_status = tk.Label(root, text="Status: Ready", font=("Arial", 10, "italic"))
    lbl_status.pack()

    tk.Button(
        root,
        text="SYNC & PROCESS ALL",
        bg="#006400",
        fg="white",
        font=("Arial", 11, "bold"),
        command=run_production_process,
    ).pack(pady=15)

    root.mainloop()


if __name__ == "__main__":
    main()
