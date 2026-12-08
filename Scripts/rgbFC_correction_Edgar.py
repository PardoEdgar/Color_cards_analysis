import numpy as np
import os
import tifffile
from tkinter import Tk, filedialog
from pathlib import Path
from concurrent.futures import ProcessPoolExecutor, as_completed
import pandas as pd

WORKING_DIR = r"I:\Edgar_workspace\MogoMogo_2023to2024"

def read_data(data, date_transect_name):
    row = data[data["date"] == date_transect_name]
    print(row)
    print(date_transect_name)
    return row["CfR"].item(), row["CfG"].item(), row["CfB"].item()    


def transform_images(file, out_folder, CFR,CFG,CFB):
    image = tifffile.imread(Path(file))
    dtype = image.dtype
    image = image.astype(np.float32)
    image[:, :, 0] *= CFR
    image[:, :, 1] *= CFG
    image[:, :, 2] *= CFB
    image = np.clip(image, 0, 65535)
    tifffile.imwrite(out_folder / Path(file).name, np.rint(image).astype(dtype))

    return Path(file).name


def process_folder_parallel(directory, data, max_workers):
    for date in directory.iterdir():
        for date_transect in date.iterdir(): 
            folder =  date_transect / "TIFF"
            #TIFF_rgbFC or TIFF_site_rgbFC"
            out_folder = date_transect / "TIFF_rgbFC"
            files = [f for f in folder.iterdir()
            if f.suffix.lower() in (".tif", ".tiff")
                and not (out_folder / f.name).exists()]
            split = date_transect.name.split("_")
            date_transect_name = f"{split[2]}_{split[3]}"
            CFR,CFG,CFB = read_data(data, date_transect_name)
            print(CFR,CFG,CFB)
            print(date_transect_name)
            os.makedirs(out_folder, exist_ok=True)
            with ProcessPoolExecutor(max_workers=max_workers) as executor:
                futures = {
                    executor.submit(
                        transform_images,
                        file,
                        out_folder, CFR,CFG,CFB
                    ): file
                    for file in files
                }
                for future in as_completed(futures):
                    print(f"Processed {future.result()}")


if __name__ == "__main__":
    Tk().withdraw()
    directory = Path(filedialog.askdirectory(initialdir=WORKING_DIR, title="Choose photos directory"))
    RGB_data = filedialog.askopenfilename(initialdir=WORKING_DIR, title="Choose FC data")
    data = pd.read_csv(Path(RGB_data))
    process_folder_parallel(directory,data, max_workers=15)


       

