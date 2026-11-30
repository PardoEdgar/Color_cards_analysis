import numpy as np
import os
import tifffile
from tkinter import Tk, filedialog
from pathlib import Path

WORKING_DIR = r"C:\Users"

CFR = 1.41703
CFG = 1
CFB = 0.7826608


def transform_images(file):
    image = tifffile.imread(Path(file))
    dtype = image.dtype
    image = image.astype(np.float32)
    image[:, :, 0] *= CFR
    image[:, :, 1] *= CFG
    image[:, :, 2] *= CFB
    return np.rint(image).astype(dtype)


if __name__ == "__main__":
    Tk().withdraw()
    folder = filedialog.askdirectory(initialdir=WORKING_DIR, title="Choose directory")
    folder = Path(folder)
    out_folder = folder.parent / "TIFF_rgbFC"
    os.makedirs(out_folder, exist_ok=True)
    for file in folder.iterdir():
        output_path = os.path.join(out_folder, file)
        if file.suffix.lower() in (".tif", ".tiff"):
            tifffile.imwrite(out_folder / file.name, transform_images(file))
            print(f"processed {file}")
