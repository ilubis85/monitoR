monitoR
================

- [monitoR](#monitor)
  - [Framework analisis](#framework-analisis)
  - [Instalasi](#instalasi)
  - [Struktur project](#struktur-project)
  - [Contoh penggunaan](#contoh-penggunaan)
  - [Contoh data](#contoh-data)
  - [Sitasi](#sitasi)

# monitoR

**monitoR** adalah package R untuk mengelola dan menganalisis data
kamera trap secara terstruktur dan reproducible, mulai dari media RAW,
ekstraksi frame, deteksi otomatis menggunakan MegaDetector, identifikasi
spesies, hingga penyusunan data *independent events*.

> **Status:** Dalam pengembangan aktif.

## Framework analisis

``` text
Media RAW
   │
   ▼
monitoR_project()
   │
   ▼
monitoR_extract_media()
   │
   ├── Foto → disalin
   └── Video → ekstraksi frame dengan FFmpeg
   │
   ▼
Metadata frame
   │
   ▼
monitoR_megadetector()
   │
   ├── Animal
   ├── Human
   └── Vehicle
   │
   ▼
Identifikasi spesies
   │
   ▼
Independent events
   │
   ▼
Analisis ekologi
```

MegaDetector digunakan untuk mendeteksi keberadaan objek, bukan untuk
menentukan spesies. Identifikasi spesies dilakukan pada tahap
berikutnya.

## Instalasi

### 1. Install `monitoR`

``` r
install.packages("pak")
pak::pak("ilubis85/monitoR")
```

### 2. Software eksternal

`monitoR` menggunakan:

- **FFmpeg** — ekstraksi frame dari video, dapat diunduh di
  <https://ffmpeg.org/download.html#build-windows>
- **ExifTool** — ekstraksi metadata media, dapat diunduh di
  <https://exiftool.org/index.html>
- **Python/Miniconda** — menjalankan MegaDetector, dapat diunduh di
  <https://www.anaconda.com/download>.
- **md_v5a.0.0.pt** — deteksi animal, human, dan vehicle, dapat diunduh
  di <https://github.com/agentmorris/MegaDetector/releases/tag/v5.0>

Setelah instalasi, tentukan lokasi executable dan model:

``` r
ffmpeg_path <- "D:/path/to/ffmpeg.exe"

exiftool_path <- "D:/path/to/exiftool.exe"

python_path <- "D:/path/to/miniconda/envs/megadetector/python.exe"

detector_script <- "D:/path/to/MegaDetector/megadetector/detection/run_detector_batch.py"

model_path <- "D:/path/to/MegaDetector/models/md_v5a.0.0.pt"
```

Periksa:

``` r
file.exists(ffmpeg_path)
file.exists(exiftool_path)
file.exists(python_path)
file.exists(detector_script)
file.exists(model_path)
```

Semua harus menghasilkan `TRUE`.

## Struktur project

``` text
project/
│
├── 02_FRAME_OUT/       # frame hasil ekstraksi
├── 03_ANIMAL/          # frame dengan deteksi animal
├── 04_SPECIES_ID/      # identifikasi spesies
├── 05_EVENTS/          # independent events
├── 06_ANALYSIS/        # analisis
├── metadata/            # metadata dan provenance
└── logs/                # log proses
```

Media RAW **tidak diubah** oleh `monitoR`.

## Contoh penggunaan

### 1. Membuat project

``` r
library(monitoR)

project <- "D:/monitoR_example"
raw <- "E:/camera_trap/RAW"

monitoR_project(
  project = project,
  raw = raw
)
```

### 2. Ekstraksi media

``` r
frames <- monitoR_extract_media(
  project = project,
  fps = 0.5,
  ffmpeg_path = ffmpeg_path,
  exiftool_path = exiftool_path
)
```

`fps = 0.5` menghasilkan sekitar satu frame setiap 2 detik.

### 3. Deteksi MegaDetector

``` r
md <- monitoR_megadetector(
  project = project,
  python_path = python_path,
  detector_script = detector_script,
  model_path = model_path,
  threshold = 0.2
)
```

Periksa hasil:

``` r
table(md$frame_class)

table(
  md$animal_detected,
  useNA = "ifany"
)
```

### 4. Identifikasi spesies

``` r
monitoR_dashboard(
  project = project
)
```

Frame yang terdeteksi sebagai animal kemudian dapat diidentifikasi
secara manual melalui dashboard.

### 5. Independent events

Setelah identifikasi spesies, data dapat diproses menjadi *independent
events* untuk analisis ekologi seperti RAI, aktivitas temporal,
community analysis, dan occupancy modelling.

## Contoh data

Package menyediakan contoh data untuk mendemonstrasikan workflow
`monitoR`. Contoh dapat digunakan untuk mengikuti tahapan:

``` text
Project
  ↓
Media extraction
  ↓
MegaDetector
  ↓
Species identification
  ↓
Independent events
```

## Sitasi

Lubis, M. I. (2026). monitoR: R package untuk manajemen dan analisis
data kamera trap (Version 0.2). Bogor, Indonesia.
<https://github.com/ilubis85/monitoR>
