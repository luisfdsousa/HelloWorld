# Image Duplicate Detection (Jupyter notebooks)

Two notebooks that scan a folder (including subfolders) for images and group
together duplicates / near-duplicates — even when copies differ in
**resolution, file format, compression, or metadata**.

Both work with photos stored **anywhere your computer can see as a folder**:
an external disk/USB drive, internal storage, a network drive, or a
cloud-synced folder (Dropbox, Google Drive desktop app, OneDrive, etc.). They
run **locally** via Jupyter so they can access drives plugged into your
computer (Google Colab cannot see those).

Both notebooks combine multiple signals via a union-find (disjoint-set), so
two images are grouped together if **any** of the methods flags them as a
match:

## 1. `image_duplicate_detection_perceptual_hash.ipynb`

Start here if you're new to notebooks — it includes a beginner-friendly
walkthrough (how to run cells, where to find your external disk's path) and
a glossary of terms. Classical CV approach, no external API/model downloads
beyond standard torchvision weights:

1. **SHA-256 file hash** – catches byte-identical copies instantly.
2. **Perceptual hash (pHash)** – resizes/grayscales/DCT-transforms each image
   into a fingerprint robust to resolution, format, and metadata changes;
   compares fingerprints via Hamming distance.
3. **ResNet-50 deep embeddings** – pretrained CNN features compared via
   cosine similarity, to also catch crops, color edits, watermarks, etc.

## 2. `image_duplicate_detection_huggingface_clip.ipynb`

Same pipeline, but the visual-similarity step uses a Hugging Face **CLIP**
model (`openai/clip-vit-base-patch32`) to compute semantic image embeddings
and compares them via cosine similarity. Includes optional sections for:

- Scaling to large collections with **FAISS** approximate nearest-neighbor
  search (avoids O(n²) all-pairs comparison).
- Swapping CLIP for other Hugging Face vision models such as
  **DINOv2** (`facebook/dinov2-base`) or **SigLIP**
  (`google/siglip-base-patch16-224`).

## Usage

1. Install [Anaconda](https://www.anaconda.com/download) (one-time) — it
   bundles Python, Jupyter, and most of the packages these notebooks need.
2. Plug in your external disk (or locate the folder you want to scan).
3. Open a terminal in this folder and run `jupyter notebook` (or
   `jupyter lab`), then open one of the `.ipynb` files.
4. Run the cells from top to bottom (Shift+Enter on each). The setup cell
   installs any missing packages.
5. Set `IMAGE_FOLDER` to the folder you want to scan (subfolders are scanned
   automatically). Examples:
   - Windows external disk: `r"D:\Photos"`
   - Mac external disk: `"/Volumes/MyDisk/Photos"`
   - Linux external disk: `"/media/yourname/MyDisk/Photos"`
6. Duplicate groups are visualized inline and exported to
   `duplicate_report.csv` next to the notebook.
7. (Optional) Review the report, then set `DRY_RUN = False` in the final
   cell to move duplicates into a `_duplicates` subfolder (originals are kept
   based on the highest resolution in each group).

### Using Google Colab instead

Both notebooks can still run on Colab if your photos are in Google Drive: add
a cell with `from google.colab import drive; drive.mount('/content/drive')`
and point `IMAGE_FOLDER` at a path under `/content/drive/MyDrive/...`. For
photos on an external disk, running locally (above) is simpler since Colab
can't see drives plugged into your computer.

## Tuning thresholds

- `PHASH_THRESHOLD` (notebook 1) – max Hamming distance between perceptual
  hashes to count as a near-duplicate. Lower = stricter.
- `EMBEDDING_SIMILARITY_THRESHOLD` / `SIMILARITY_THRESHOLD` – min cosine
  similarity between deep embeddings to count as a near-duplicate. Closer to
  1.0 = stricter. Start high (~0.97) and lower it gradually while reviewing
  the visualized groups.
