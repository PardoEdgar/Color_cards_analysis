import numpy as np
import os
import tifffile
from tkinter import Tk, filedialog
from pathlib import Path
from concurrent.futures import ProcessPoolExecutor, as_completed

WORKING_DIR = r"I:\Edgar_workspace\MogoMogo_2023to2024"

CFR =0.491395534

CFG = 0.488409296

CFB = 0.488639687


def transform_images(file, out_folder):
    image = tifffile.imread(Path(file))
    dtype = image.dtype
    image = image.astype(np.float32)
    image[:, :, 0] *= CFR
    image[:, :, 1] *= CFG
    image[:, :, 2] *= CFB
    image = np.clip(image, 0, 65535)
    tifffile.imwrite(out_folder / Path(file).name, np.rint(image).astype(dtype))

    return Path(file).name


def process_folder_parallel(folder, max_workers):
    folder = Path(folder)
    #TIFF_rgbFC or TIFF_site_rgbFC"
    out_folder = folder.parent / "TIFF_site_rgbFC"
    os.makedirs(out_folder, exist_ok=True)
    with ProcessPoolExecutor(max_workers=max_workers) as executor:
        futures = {
            executor.submit(
                transform_images,
                file,
                out_folder
            ): file
            for file in folder.iterdir() if file.suffix.lower() in (".tif", ".tiff")
        }
        for future in as_completed(futures):
            print(f"Processed {future.result()}")


if __name__ == "__main__":
    Tk().withdraw()
    folder = filedialog.askdirectory(initialdir=WORKING_DIR, title="Choose directory")
    process_folder_parallel(folder, max_workers=15)
       

