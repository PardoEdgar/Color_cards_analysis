import zlib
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

doc = Metashape.app.document
chunks = doc.chunks


def extract_images_name():
    Photos_names = []
    for chunk in chunks:
        split = chunk.label.split("_")
        site_name, Month, Year, Transect = split[0], split[2], split[3], split[4]
        markers = chunk.markers
        camera_times = []
        for camera in chunk.cameras:
            camera_meta = camera.photo.imageMeta()
            time_str = camera_meta["Exif/DateTimeOriginal"]
            camera_time = datetime.strptime(time_str, "%Y:%m:%d %H:%M:%S")
            if time_str:
                camera_times.append(datetime.strptime(time_str, "%Y:%m:%d %H:%M:%S"))
        first_photo_time = min(camera_times)
        markers = chunk.markers
        for marker in markers:
            if (
                marker.group is not None
                and re.fullmatch(
                    r"Colony_\d+_T\d", marker.group.label
                )
            ):
                for cam, proj in marker.projections.items():
                    if cam.enabled:
                        cam_path = Path(cam.photo.path)
                        camera_meta = cam.photo.imageMeta()
                        time_str = camera_meta["Exif/DateTimeOriginal"]
                        camera_time = datetime.strptime(time_str, "%Y:%m:%d %H:%M:%S")
                        Hour = camera_time.hour
                        minutes_noncorrected = camera_time.minute
                        minutes = (camera_time - first_photo_time).total_seconds() / 60
                        split_marker = marker.group.label.split("_")
                        Type = split_marker[2]
                        species =  "P.lacera"
                        if Type == "T1":
                            species = "P.capitata"
                        elif Type == "T3":
                            species = "P.lacera"
                            print(marker.group.label)
                        Photos_names.append(
                            {
                                "Month": Month,
                                "Year":Year,
                                "point": marker.label,
                                "Colony_ID": marker.group.label,
                                "site_name": site_name,
                                "Transect": Transect,
                                "names": cam.label,
                                "Species": species,
                                "marker": marker.label,
                                "X_location_pixel": proj.coord.x,
                                "Y_location_pixel": proj.coord.y,
                                "cam_path": cam_path,
                                "camera_time": camera_time,
                                "Hour": Hour,
                                "Minutes_noncorrected": minutes_noncorrected,
                                "minutes": minutes,
                            }
                        )

    return pd.DataFrame(Photos_names), site_name, Transect, Month, Year


def pixel_extraction(Photos_names):
    New_pixels = []
    for _, row in Photos_names.iterrows():
        path = Path(row["cam_path"])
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
        
        for _ in range(25):
            dx = int(rng.integers(-3, 3))
            dy = int(rng.integers(-3, 3))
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
     Photos_names, site_name, Transect, Month, Year = extract_images_name()
     output_directory = Metashape.app.getExistingDirectory(
        "Select the output directory:", "C:/"
    )
    output_path_photo_name = os.path.join(
        output_directory, f"Colony_pixels_{site_name}_{Transect}_TIFF_site_rgbFC.csv"
    )
    exists = os.path.exists(output_path_photo_name)
    if exists:
        done = set(make_key(pd.read_csv(output_path_photo_name, usecols=KEY_COLS, dtype=str)))
        Photos_names = Photos_names[~make_key(Photos_names).isin(done)]
    if Photos_names.empty:
        print("No hay chunks nuevos. El CSV no se modificó.")
        return
    New_pixels = pixel_extraction(Photos_names)
    New_pixels.to_csv(output_path_photo_name, mode="a", header=not exists, index=False)
    print(f"Se agregaron {len(New_pixels)} filas de {make_key(Photos_names).nunique()} chunk(s) nuevo(s).")

main()
