import numpy as np
from skimage import io, color, measure
from PIL import Image 
import pandas as pd 
from pathlib import Path 


## helper functions to compute the image properties
# expect images in RGB format

def load_rgb(img_path):
    "Load an image as an RGB uint8 array"
    with Image.open(img_path) as im:
        return np.array(im.convert("RGB"))

def get_dpi(img_path):
    """
    Read the DPI stored in the image file's meta data
    Returns dpi or None if the file has no DPI info
    Use the DPI of the matching colored bersion
    """
    with Image.open(img_path) as im:
        dpi = im.info.get("dpi")
    if dpi is not None:
        return float(dpi[0])

    # fall back to the colored version of the same image
    if img_path.stem.endswith("_bw"):
        colored_path = img_path.with_name(img_path.stem[:-3] + "_c" + img_path.suffix) 
        if colored_path.exists():
            with Image.open(colored_path) as im:
                dpi = im.info.get("dpi")
            if dpi is not None:
                return float(dpi[0])

    return None

    
def compute_luminance(img):
    """
    Compute the mean luminance of an image
    """

    gray = color.rgb2gray(img)  # convert to grayscale
    return np.mean(gray) * 255    

def compute_contrast(img):
    """
    Compute contrast of an image as standard deviation
    of the grayscale pixel values
    """

    gray = color.rgb2gray(img)  # convert to grayscale
    return np.std(gray) * 255

def compute_entropy(img):
    """
    Compute Shannon entropy of an image
    """

    gray = color.rgb2gray(img) # convert to grayscale
    gray = (gray * 255.0).astype("uint8")
    return measure.shannon_entropy(gray)

def compute_CIELAB_values(img):
    """ 
    Convert RGB image to CIELAB color space and compute the 
    mean values of the three components
    """

    cielab = color.rgb2lab(img, illuminant="D65")
    return np.mean(cielab, axis=(0,1))
    

def process_images(imgs_folder_path, results_path=Path("image_analysis_results.csv")):

    img_paths = sorted(imgs_folder_path.glob("*.jpg"))
    results = []

    # progress counter
    for i, img_path in enumerate(img_paths, start = 1):
        print(f"[{i}/{len(img_paths)}] {img_path.name}")

    for img_path in img_paths:

        img = load_rgb(img_path)
        L,a,b = compute_CIELAB_values(img)
        dpi = get_dpi(img_path)

        results.append({
            "filename": img_path.name,
            "height": img.shape[0],
            "width": img.shape[1],
            "dpi": dpi,  # only use dpi_x since images are quadratic
            "luminance": compute_luminance(img),
            "contrast": compute_contrast(img),
            "entropy": compute_entropy(img),
            "CIELAB-L*": L,
            "CIELAB-a*": a,
            "CIELAB-b*": b,
        })

    # convert to pandas DataFrame and save as csv
    results_df = pd.DataFrame(results)
    results_df.to_csv(results_path, index=False)
    print(f"Results saved to {results_path}")

    return results_df

if __name__ == "__main__":
    
    # run analysis
    folder_path = Path("path/to/F1_INFO_image_database")
    results_df = process_images(folder_path, Path("/output_path/image_properties.csv"))
    print(results_df)