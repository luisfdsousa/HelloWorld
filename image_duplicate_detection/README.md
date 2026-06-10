# Image Duplicate Detection (Colab notebooks)

Two Colab notebooks that scan a folder (including subfolders) for images and
group together duplicates / near-duplicates — even when copies differ in
**resolution, file format, compression, or metadata**.

Both notebooks combine multiple signals via a union-find (disjoint-set), so
two images are grouped together if **any** of the methods flags them as a
match:

## 1. `image_duplicate_detection_perceptual_hash.ipynb`

Classical CV approach, no external API/model downloads beyond standard
torchvision weights:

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

1. Open either notebook in [Google Colab](https://colab.research.google.com/).
2. Run the setup cell to install dependencies and mount Google Drive.
3. Set `IMAGE_FOLDER` to the folder you want to scan (subfolders are scanned
   automatically).
4. Run all cells. Duplicate groups are visualized inline and exported to
   `duplicate_report.csv`.
5. (Optional) Review the report, then set `DRY_RUN = False` in the final
   cell to move duplicates into a `_duplicates` subfolder (originals are kept
   based on the highest resolution in each group).

## Tuning thresholds

- `PHASH_THRESHOLD` (notebook 1) – max Hamming distance between perceptual
  hashes to count as a near-duplicate. Lower = stricter.
- `EMBEDDING_SIMILARITY_THRESHOLD` / `SIMILARITY_THRESHOLD` – min cosine
  similarity between deep embeddings to count as a near-duplicate. Closer to
  1.0 = stricter. Start high (~0.97) and lower it gradually while reviewing
  the visualized groups.
