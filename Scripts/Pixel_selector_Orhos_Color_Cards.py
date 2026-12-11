from math import floor
import cv2
from numpy import shape
import Metashape
import numpy as np
import pandas as pd
import os
import re
import random
import tkinter as tk
import tifffile
from pathlib import Path
from datetime import datetime
import zlib

doc = Metashape.app.document
chunks = doc.chunks


def extract_images_name():
    Photos_names = []
    for chunk in chunks:
        split = chunk.label.split("_")
        site_name, Month, Year, Transect = split[0], split[2], split[3], split[4]
        camera_times = []
        for camera in chunk.cameras:
            camera_meta = camera.photo.imageMeta()
            time_str = camera_meta["Exif/DateTimeOriginal"]
            if time_str is None:
                print(f"No date in EXIF for {camera.photo.path}")
                continue
            camera_times.append(datetime.strptime(time_str, "%Y:%m:%d %H:%M:%S"))
    
        if not camera_times:
            print(f"No EXIF dates in chunk {chunk.label}, skipped")
            continue
        first_photo_time = min(camera_times)

        grey_patches = ["G0","G1","G2","G3","G4","G5"]
        cards = {}
        for m in chunk.markers:
            if (m.group and re.fullmatch(r"Card_\d+", m.group.label)
                    and re.fullmatch(r"point \d+", m.label)):
                cards.setdefault(m.group.label, []).append(m)

        for card_id, markers in cards.items():
            if len(markers) != 6:
                print(f"{chunk.label} {card_id}: tiene {len(markers)} markers (se esperaban 5), se omite")
                continue

            markers.sort(key=lambda m: int(m.label.split()[1]))
            patch_by_marker = dict(zip(markers, grey_patches))

            for marker, patch in patch_by_marker.items():
                for cam, proj in marker.projections.items():
                        if cam.enabled:
                                cam_path = Path(cam.photo.path)
                                camera_meta = cam.photo.imageMeta()
                                time_str = camera_meta["Exif/DateTimeOriginal"]
                                camera_time = datetime.strptime(time_str, "%Y:%m:%d %H:%M:%S")
                                Hour = camera_time.hour
                                minutes_noncorrected = camera_time.minute
                                minutes = (camera_time - first_photo_time).total_seconds() / 60
                                Photos_names.append(
                                    {
                                        "Month": Month,
                                        "Year":Year,
                                        "Card_ID": marker.group.label,
                                        "site_name": site_name,
                                        "Transect": Transect,
                                        "names": cam.label,
                                        "marker": patch,
                                        "X_location_pixel": proj.coord.x,
                                        "Y_location_pixel": proj.coord.y,
                                        "cam_path": cam_path,
                                        "camera_time": camera_time,
                                        "Hour": Hour,
                                        "Minutes_noncorrected": minutes_noncorrected,
                                        "minutes": minutes,
                                    }
                                )

    return pd.DataFrame(Photos_names), site_name, Transect


def pixel_extraction(Photos_names):
    New_pixels = []
    for _, row in Photos_names.iterrows():
        path = Path(row["cam_path"])
        #TIFF_rgbFC or TIFF or TIFF_site_rgbFC
        path = path.parent.parent / Path("TIFF_site_rgbFC") / f"{path.stem}.tif"
        Grey_world_img = tifffile.imread(str(path))
        arr = np.array(Grey_world_img)
        Height, Width = arr.shape[:2]
        center_X = row["X_location_pixel"]
        center_Y = row["Y_location_pixel"]
        if not (0 <= center_X < Width and 0 <= center_Y < Height):
            continue

        seed = zlib.crc32(f"{row['names']}|{row['marker']}|{row['cam_path']}".encode())
        rng = np.random.default_rng(seed)
        
        for _ in range(50):
            dx = int(rng.integers(-20, 20))
            dy = int(rng.integers(-20, 20))
            nx = int(floor(center_X) + dx)
            ny = int(floor(center_Y) + dy)
            # print(f"Image shape {arr.shape}")
            # print(f"nx range: {np.min(nx), np.max(nx)}, ny range: {np.min(ny), np.max(ny)}")
            if 0 <= nx < Width and 0 <= ny < Height:
                R, G, B = arr[ny, nx, 0], arr[ny, nx, 1], arr[ny, nx, 2]
                New_pixels.append(
                    {
                        **row.to_dict(),
                        "X_ran_location_pixel": nx,
                        "y_ran_location_pixel": ny,
                        "R": float(R),
                        "G": float(G),
                        "B": float(B),
                    }
                )

    return pd.DataFrame(New_pixels)

KEY_COLS = ["site_name", "Month", "Year", "Transect"]

def make_key(df):
    return df[KEY_COLS].astype(str).agg("_".join, axis=1)


def main():
    Photos_names, site_name, Transect = extract_images_name()
    output_directory = Metashape.app.getExistingDirectory(
        "Select the output directory:", "C:/"
    )
    output_path_photo_name = os.path.join(
        output_directory, f"RGB_pixels_{site_name}_{Transect}TIFF_site_rgbFC.csv"
    )
    exists = os.path.exists(output_path_photo_name)
    if exists:
        done = set(make_key(pd.read_csv(output_path_photo_name, usecols=KEY_COLS, dtype=str)))
        Photos_names = Photos_names[~make_key(Photos_names).isin(done)]
    if Photos_names.empty:
        print("No new chunks. CSV was not modified.")
        return
    New_pixels = pixel_extraction(Photos_names)
    New_pixels.to_csv(output_path_photo_name, mode="a", header=not exists, index=False)
    print(f"There were added pixels from new chunks")

main()
