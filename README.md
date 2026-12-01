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

Package menyediakan data kamera trap contoh di dalam
`inst/extdata/example/`. Data ini digunakan untuk mendemonstrasikan
workflow `monitoR` tanpa memerlukan data kamera trap pengguna.

### 1. Mengakses data contoh

``` r
library(monitoR)

example_dir <- monitoR::monitoR_example()

example_dir
```

Melihat isi data contoh:

``` r
list.files(example_dir, recursive = TRUE)
```

Tentukan lokasi folder data contoh serta folder output yang akan
dihasilkan:

``` r
raw <- "D:/path/to/RAW_data"

project <- "D:/path/to/Output_data"
```

### 2. Membuat project

``` r
monitoR_project(project = project, raw = raw)
```

### 3. Ekstraksi media

``` r
frames <- monitoR_extract_media(
  project = project, fps = 0.5,
  ffmpeg_path = ffmpeg_path,
  exiftool_path = exiftool_path)
```

`fps = 0.5` menghasilkan sekitar satu frame setiap 2 detik.

Metadata hasil ekstraksi disimpan di dalam folder:

``` text
metadata/
├── frame_metadata.csv
├── source_media_metadata.csv
└── media_extraction_run.csv
```

### 4. Deteksi MegaDetector

``` r
md <- monitoR_megadetector(
  project = project, python_path = python_path,
  detector_script = detector_script,
  model_path = model_path,
  threshold = 0.2)
```

Periksa hasil:

``` r
table(md$frame_class)

table(md$animal_detected, useNA = "ifany")
```

Frame yang terdeteksi sebagai animal akan disimpan di:

``` text
03_ANIMAL/
```

### 5. Identifikasi spesies

``` r
monitoR_dashboard(project = project)
```

Frame yang terdeteksi sebagai animal kemudian dapat diidentifikasi
secara manual melalui dashboard.

<div class="figure" style="text-align: center">

<img src="docs/Dashboard.png" alt="Tampilan Dashboard Untuk Anotasi Species" width="100%" />
<p class="caption">

Tampilan Dashboard Untuk Anotasi Species
</p>

</div>

### 6. Independent events

Setelah identifikasi spesies, data dapat diproses menjadi *independent
events* untuk analisis ekologi seperti RAI, aktivitas temporal,
*community analysis*, dan *occupancy modelling*.

## Contoh data

Contoh data disimpan secara internal dalam package pada:

``` text
inst/
└── extdata/
    └── example/
        └── RAW/
```

Contoh tersebut dapat digunakan untuk mengikuti tahapan:

``` text
Example RAW
     ↓
monitoR_project()
     ↓
monitoR_extract_media()
     ↓
MegaDetector
     ↓
Species identification
     ↓
Independent events
```

Dengan demikian, contoh pada README menggunakan **data yang tersedia
bersama package**, sehingga workflow dapat direproduksi tanpa bergantung
pada lokasi file RAW pengguna.

## Sitasi

Lubis, M. I. (2026). *monitoR: R package untuk manajemen dan analisis
data kamera trap* (Version 0.2). Bogor, Indonesia.
<https://github.com/ilubis85/monitoR>
