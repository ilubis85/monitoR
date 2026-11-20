#' Extract camera-trap photos and video frames with metadata
#'
#' Photos are copied directly from the RAW directory, while videos
#' are converted into frames using FFmpeg. Metadata from the original
#' media are extracted using ExifTool and linked to every generated frame.
#'
#' For video frames, datetime is calculated as:
#'
#' video_datetime + (frame_number - 1) / extraction_fps
#'
#' @param project Character. Path to a monitoR project.
#' @param fps Numeric. Extraction frame rate.
#'   For example, fps = 0.5 extracts one frame every 2 seconds.
#' @param ffmpeg_path Character. Path to FFmpeg executable.
#' @param exiftool_path Character. Path to ExifTool executable.
#' @param overwrite Logical. Whether existing frames/photos should
#'   be overwritten.
#' @param min_video_size_mb Numeric. Minimum video size in MB.
#' @param min_video_duration_sec Numeric. Minimum video duration
#'   in seconds.
#'
#' @return A data frame containing metadata for every photo/frame.
#'
#' @export
monitoR_extract_media <- function(
    project,
    fps = 0.5,
    ffmpeg_path = "ffmpeg",
    exiftool_path = "exiftool",
    overwrite = FALSE,
    min_video_size_mb = 0.05,
    min_video_duration_sec = 2
) {

  # ==========================================================
  # 1. VALIDATION
  # ==========================================================

  if (!is.numeric(fps) ||
      length(fps) != 1 ||
      is.na(fps) ||
      fps <= 0) {

    stop(
      "`fps` must be a single numeric value greater than 0."
    )
  }

  if (!is.numeric(min_video_size_mb) ||
      length(min_video_size_mb) != 1 ||
      is.na(min_video_size_mb) ||
      min_video_size_mb < 0) {

    stop(
      "`min_video_size_mb` must be a non-negative numeric value."
    )
  }

  if (!is.numeric(min_video_duration_sec) ||
      length(min_video_duration_sec) != 1 ||
      is.na(min_video_duration_sec) ||
      min_video_duration_sec < 0) {

    stop(
      "`min_video_duration_sec` must be a non-negative numeric value."
    )
  }


  # ==========================================================
  # 2. REQUIRED PACKAGE
  # ==========================================================

  if (!requireNamespace(
    "lubridate",
    quietly = TRUE
  )) {

    stop(
      "Package 'lubridate' is required.\n",
      "Install it using:\n",
      "install.packages('lubridate')"
    )
  }


  # ==========================================================
  # 3. CHECK FFMPEG
  # ==========================================================

  if (ffmpeg_path == "ffmpeg") {

    ffmpeg_check <- Sys.which("ffmpeg")

    if (ffmpeg_check == "") {

      stop(
        "FFmpeg was not found in PATH.\n",
        "Please provide the full path to ffmpeg.exe."
      )
    }

    ffmpeg_path <- ffmpeg_check
  }

  if (!file.exists(ffmpeg_path)) {

    stop(
      "FFmpeg executable does not exist:\n",
      ffmpeg_path
    )
  }


  # ==========================================================
  # 4. CHECK EXIFTOOL
  # ==========================================================

  if (exiftool_path == "exiftool") {

    exiftool_check <- Sys.which("exiftool")

    if (exiftool_check == "") {

      stop(
        "ExifTool was not found in PATH.\n",
        "Please provide the full path to exiftool.exe."
      )
    }

    exiftool_path <- exiftool_check
  }

  if (!file.exists(exiftool_path)) {

    stop(
      "ExifTool executable does not exist:\n",
      exiftool_path
    )
  }


  # ==========================================================
  # 5. LOAD MONITOR PROJECT CONFIGURATION
  # ==========================================================

  config <- monitoR_config(project)

  raw_path <- normalizePath(
    config$raw_path,
    winslash = "/",
    mustWork = TRUE
  )

  frame_output <- normalizePath(
    config$frame_output,
    winslash = "/",
    mustWork = FALSE
  )

  metadata_path <- normalizePath(
    config$metadata_path,
    winslash = "/",
    mustWork = FALSE
  )

  dir.create(
    frame_output,
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    metadata_path,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ==========================================================
  # 6. FIND ALL MEDIA FILES
  # ==========================================================

  media_files <- list.files(
    raw_path,
    recursive = TRUE,
    full.names = TRUE
  )

  media_files <- media_files[
    grepl(
      "\\.(jpg|jpeg|png|avi|mp4|mov)$",
      media_files,
      ignore.case = TRUE
    )
  ]

  # ----------------------------------------------------------
  # No media found
  # ----------------------------------------------------------

  if (length(media_files) == 0) {

    message("")
    message("==========================================")
    message("       monitoR - Media Extraction")
    message("==========================================")
    message("[SKIP] No supported media found in:")
    message("       ", raw_path)
    message("")
    message(
      "Supported formats: JPG, JPEG, PNG, AVI, MP4, MOV"
    )
    message("")

    return(
      invisible(
        data.frame()
      )
    )
  }

  media_files <- normalizePath(
    media_files,
    winslash = "/",
    mustWork = TRUE
  )

  media_ext <- tolower(
    tools::file_ext(media_files)
  )

  n_photo <- sum(
    media_ext %in% c(
      "jpg",
      "jpeg",
      "png"
    )
  )

  n_video <- sum(
    media_ext %in% c(
      "avi",
      "mp4",
      "mov"
    )
  )


  # ==========================================================
  # 7. START MESSAGE
  # ==========================================================

  message("")
  message("==========================================")
  message("       monitoR - Media Extraction")
  message("==========================================")

  message(
    "RAW directory : ",
    raw_path
  )

  message(
    "Output        : ",
    frame_output
  )

  message(
    "Photos        : ",
    n_photo
  )

  message(
    "Videos        : ",
    n_video
  )

  message(
    "Total media   : ",
    length(media_files)
  )

  message(
    "Extraction FPS: ",
    fps
  )

  message(
    "Frame interval: ",
    round(
      1 / fps,
      3
    ),
    " seconds"
  )

  message("")


  # ==========================================================
  # 8. EXTRACT SOURCE METADATA USING EXIFTOOL
  # ==========================================================
  #
  # IMPORTANT:
  #
  # Windows command lines can break file paths containing spaces.
  # Therefore:
  #
  # 1. Files are processed in batches.
  # 2. Each file path is wrapped using shQuote().
  #
  # ==========================================================

  message(
    "[INFO] Extracting metadata using ExifTool..."
  )

  batch_size <- 50

  file_batches <- split(
    media_files,
    ceiling(
      seq_along(media_files) /
        batch_size
    )
  )

  metadata_list <- vector(
    "list",
    length(file_batches)
  )


  # ----------------------------------------------------------
  # Process ExifTool batches
  # ----------------------------------------------------------

  for (b in seq_along(file_batches)) {

    batch_files <- file_batches[[b]]

    message(
      "       Batch ",
      b,
      "/",
      length(file_batches),
      " (",
      length(batch_files),
      " files)"
    )

    tmp_metadata <- tempfile(
      fileext = ".csv"
    )


    # --------------------------------------------------------
    # ExifTool arguments
    # --------------------------------------------------------

    exif_args <- c(
      "-csv",
      "-q",
      "-q",
      "-FileName",
      "-Directory",
      "-FilePath",
      "-FileModifyDate",
      "-CreateDate",
      "-DateTimeOriginal",
      "-Make",
      "-Model",
      "-CameraModelName",
      "-Duration#",
      "-VideoFrameRate#",
      "-ImageWidth",
      "-ImageHeight",

      # IMPORTANT:
      # Quote every file path because Windows paths may
      # contain spaces.
      shQuote(batch_files)
    )


    # --------------------------------------------------------
    # Run ExifTool
    # --------------------------------------------------------

    exif_status <- tryCatch(

      system2(
        command = exiftool_path,
        args = exif_args,
        stdout = tmp_metadata,
        stderr = TRUE
      ),

      error = function(e) {

        stop(
          "ExifTool failed in batch ",
          b,
          ":\n",
          conditionMessage(e)
        )
      }
    )


    # --------------------------------------------------------
    # Check output
    # --------------------------------------------------------

    if (!file.exists(tmp_metadata)) {

      stop(
        "ExifTool did not create metadata output ",
        "for batch ",
        b,
        "."
      )
    }


    # --------------------------------------------------------
    # Read batch metadata
    # --------------------------------------------------------

    batch_metadata <- read.csv(
      tmp_metadata,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


    # --------------------------------------------------------
    # Store batch
    # --------------------------------------------------------

    metadata_list[[b]] <-
      batch_metadata

    unlink(tmp_metadata)
  }


  # ==========================================================
  # 9. STANDARDIZE EXIFTOOL BATCH COLUMNS
  # ==========================================================

  # Different batches may contain different metadata fields.
  # Therefore, create the union of all columns first.

  all_metadata_columns <- unique(
    unlist(
      lapply(
        metadata_list,
        names
      )
    )
  )


  # ----------------------------------------------------------
  # Add missing columns to each batch
  # ----------------------------------------------------------

  metadata_list <- lapply(
    metadata_list,
    function(x) {

      missing_columns <- setdiff(
        all_metadata_columns,
        names(x)
      )

      if (
        length(missing_columns) > 0
      ) {

        for (col in missing_columns) {

          x[[col]] <- NA_character_

        }
      }

      # Reorder columns
      x[
        ,
        all_metadata_columns,
        drop = FALSE
      ]
    }
  )


  # ----------------------------------------------------------
  # Combine all batches
  # ----------------------------------------------------------

  source_metadata <- do.call(
    rbind,
    metadata_list
  )

  rownames(source_metadata) <- NULL


  # ----------------------------------------------------------
  # Standardize required ExifTool columns
  # ----------------------------------------------------------

  required_exif_columns <- c(
    "SourceFile",
    "FileName",
    "Directory",
    "FilePath",
    "FileModifyDate",
    "CreateDate",
    "DateTimeOriginal",
    "Make",
    "Model",
    "CameraModelName",
    "Duration#",
    "VideoFrameRate#",
    "ImageWidth",
    "ImageHeight"
  )

  missing_required <- setdiff(
    required_exif_columns,
    names(source_metadata)
  )

  if (
    length(missing_required) > 0
  ) {

    for (col in missing_required) {

      source_metadata[[col]] <-
        NA_character_

    }
  }


  # ----------------------------------------------------------
  # Reorder core columns
  # ----------------------------------------------------------

  source_metadata <- source_metadata[
    ,
    required_exif_columns,
    drop = FALSE
  ]


  message(
    "[OK] ExifTool metadata extracted: ",
    nrow(source_metadata),
    " records"
  )


  # ==========================================================
  # 10. STANDARDIZE SOURCE FILE PATH
  # ==========================================================

  if (
    "FilePath" %in% names(source_metadata)
  ) {

    source_metadata$source_file <-
      normalizePath(
        source_metadata$FilePath,
        winslash = "/",
        mustWork = FALSE
      )

  } else {

    source_metadata$source_file <-
      file.path(
        source_metadata$Directory,
        source_metadata$FileName
      )

    source_metadata$source_file <-
      normalizePath(
        source_metadata$source_file,
        winslash = "/",
        mustWork = FALSE
      )
  }


  # ==========================================================
  # 11. DATETIME PARSER
  # ==========================================================

  parse_exif_datetime <- function(x) {

    if (
      length(x) == 0 ||
      is.na(x) ||
      x == ""
    ) {

      return(
        as.POSIXct(
          NA,
          tz = "Asia/Jakarta"
        )
      )
    }


    result <- tryCatch(

      lubridate::parse_date_time(
        x,
        orders = c(
          "Y:m:d H:M:S z",
          "Y:m:d H:M:S",
          "Y-m-d H:M:S z",
          "Y-m-d H:M:S",
          "Y/m/d H:M:S z",
          "Y/m/d H:M:S"
        ),
        tz = "Asia/Jakarta"
      ),

      error = function(e) {

        as.POSIXct(
          NA,
          tz = "Asia/Jakarta"
        )
      }
    )

    result
  }


  # ==========================================================
  # 12. PREPARE RESULT OBJECT
  # ==========================================================

  all_frame_metadata <- vector(
    "list",
    length(media_files)
  )

  result_index <- 0

  started <- Sys.time()


  # ==========================================================
  # 13. PROCESS EACH MEDIA FILE
  # ==========================================================

  for (i in seq_along(media_files)) {

    source_file <- media_files[i]

    ext <- tolower(
      tools::file_ext(
        source_file
      )
    )


    # --------------------------------------------------------
    # Relative path from RAW directory
    # --------------------------------------------------------

    relative_path <- substring(
      source_file,
      nchar(raw_path) + 2
    )

    relative_dir <- dirname(
      relative_path
    )


    # --------------------------------------------------------
    # Camera ID
    # --------------------------------------------------------

    camera_id <- basename(
      relative_dir
    )


    # --------------------------------------------------------
    # Find ExifTool metadata
    # --------------------------------------------------------

    src <- source_metadata[
      source_metadata$source_file ==
        source_file,
      ,
      drop = FALSE
    ]


    if (
      nrow(src) == 0
    ) {

      warning(
        "Metadata not found for:\n",
        source_file
      )

      src <- data.frame(
        source_file =
          source_file,
        stringsAsFactors =
          FALSE
      )
    }


    # ========================================================
    # 14. PROCESS PHOTO
    # ========================================================

    if (
      ext %in% c(
        "jpg",
        "jpeg",
        "png"
      )
    ) {

      output_dir <- file.path(
        frame_output,
        relative_dir
      )

      dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
      )


      # ------------------------------------------------------
      # Output filename
      # ------------------------------------------------------

      output_file <- file.path(
        output_dir,
        basename(source_file)
      )


      # ------------------------------------------------------
      # Copy photo
      # ------------------------------------------------------

      if (
        !file.exists(output_file) ||
        overwrite
      ) {

        copied <- file.copy(
          from = source_file,
          to = output_file,
          overwrite = overwrite
        )

        if (!copied) {

          warning(
            "Failed to copy photo:\n",
            source_file
          )

          next
        }
      }


      # ------------------------------------------------------
      # Determine photo datetime
      # ------------------------------------------------------

      datetime <- as.POSIXct(
        NA,
        tz = "Asia/Jakarta"
      )

      datetime_source <-
        NA_character_

      date_fields <- c(
        "DateTimeOriginal",
        "CreateDate",
        "FileModifyDate"
      )


      for (field in date_fields) {

        if (
          field %in% names(src) &&
          !is.na(src[[field]][1]) &&
          src[[field]][1] != ""
        ) {

          parsed_datetime <-
            parse_exif_datetime(
              src[[field]][1]
            )

          if (!is.na(parsed_datetime)) {

            datetime <-
              parsed_datetime

            datetime_source <-
              field

            break
          }
        }
      }


      # ------------------------------------------------------
      # Image dimensions
      # ------------------------------------------------------

      image_width <- NA_real_
      image_height <- NA_real_

      if (
        "ImageWidth" %in% names(src)
      ) {

        image_width <-
          suppressWarnings(
            as.numeric(
              src$ImageWidth[1]
            )
          )
      }

      if (
        "ImageHeight" %in% names(src)
      ) {

        image_height <-
          suppressWarnings(
            as.numeric(
              src$ImageHeight[1]
            )
          )
      }


      # ------------------------------------------------------
      # Create frame ID
      # ------------------------------------------------------

      result_index <-
        result_index + 1

      frame_id <- sprintf(
        "FRAME_%07d",
        result_index
      )


      # ------------------------------------------------------
      # Create photo metadata
      # ------------------------------------------------------

      all_frame_metadata[[result_index]] <-
        data.frame(

          frame_id =
            frame_id,

          camera_id =
            camera_id,

          frame_file =
            basename(
              output_file
            ),

          frame_path =
            normalizePath(
              output_file,
              winslash = "/",
              mustWork = FALSE
            ),

          source_file =
            source_file,

          source_relative_path =
            relative_path,

          media_type =
            "photo",

          frame_number =
            NA_integer_,

          frame_time_sec =
            NA_real_,

          video_datetime =
            as.POSIXct(
              NA,
              tz = "Asia/Jakarta"
            ),

          datetime =
            datetime,

          datetime_source =
            datetime_source,

          duration_sec =
            NA_real_,

          source_fps =
            NA_real_,

          image_width =
            image_width,

          image_height =
            image_height,

          detection_type =
            NA_character_,

          confidence =
            NA_real_,

          CI =
            NA_real_,

          bbox_x =
            NA_real_,

          bbox_y =
            NA_real_,

          bbox_width =
            NA_real_,

          bbox_height =
            NA_real_,

          stringsAsFactors =
            FALSE
        )

      next
    }


    # ========================================================
    # 15. PROCESS VIDEO
    # ========================================================

    if (
      ext %in% c(
        "avi",
        "mp4",
        "mov"
      )
    ) {


      # ------------------------------------------------------
      # Video file size
      # ------------------------------------------------------

      file_size_mb <-
        file.info(
          source_file
        )$size /
        1024^2


      # ------------------------------------------------------
      # Skip very small videos
      # ------------------------------------------------------

      if (
        file_size_mb <
        min_video_size_mb
      ) {

        message(
          "Skipping small video: ",
          basename(source_file),
          " (",
          round(
            file_size_mb,
            3
          ),
          " MB)"
        )

        next
      }


      # ------------------------------------------------------
      # Video duration
      #
      # IMPORTANT:
      # ExifTool field is Duration#
      # ------------------------------------------------------

      duration_sec <- NA_real_

      if (
        "Duration#" %in% names(src)
      ) {

        duration_sec <-
          suppressWarnings(
            as.numeric(
              src$`Duration#`[1]
            )
          )
      }


      # ------------------------------------------------------
      # Skip short videos
      # ------------------------------------------------------

      if (
        !is.na(duration_sec) &&
        duration_sec <
        min_video_duration_sec
      ) {

        message(
          "Skipping short video: ",
          basename(source_file),
          " (duration = ",
          round(
            duration_sec,
            2
          ),
          " sec)"
        )

        next
      }


      # ------------------------------------------------------
      # Determine video start datetime
      #
      # Priority:
      # 1. FileModifyDate
      # 2. DateTimeOriginal
      # 3. CreateDate
      # ------------------------------------------------------

      video_datetime <-
        as.POSIXct(
          NA,
          tz = "Asia/Jakarta"
        )

      datetime_source <-
        NA_character_

      date_fields <- c(
        "FileModifyDate",
        "DateTimeOriginal",
        "CreateDate"
      )


      for (field in date_fields) {

        if (
          field %in% names(src) &&
          !is.na(src[[field]][1]) &&
          src[[field]][1] != ""
        ) {

          parsed_datetime <-
            parse_exif_datetime(
              src[[field]][1]
            )

          if (!is.na(parsed_datetime)) {

            video_datetime <-
              parsed_datetime

            datetime_source <-
              field

            break
          }
        }
      }


      # ------------------------------------------------------
      # Video name
      # ------------------------------------------------------

      video_name <-
        tools::file_path_sans_ext(
          basename(source_file)
        )


      # ------------------------------------------------------
      # Output directory
      # ------------------------------------------------------

      output_dir <- file.path(
        frame_output,
        relative_dir
      )

      dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
      )


      # ------------------------------------------------------
      # Frame filename pattern
      # ------------------------------------------------------

      frame_pattern <- file.path(
        output_dir,
        paste0(
          video_name,
          "_frame_%06d.jpg"
        )
      )


      message(
        "[",
        i,
        "/",
        length(media_files),
        "] Processing video: ",
        basename(source_file)
      )


      # ======================================================
      # 16. FFMPEG FRAME EXTRACTION
      # ======================================================

      ffmpeg_args <- c(
        "-hide_banner",
        "-loglevel",
        "error",
        "-y",

        "-i",
        shQuote(source_file),

        "-vf",
        paste0(
          "fps=",
          fps
        ),

        "-q:v",
        "2",

        shQuote(frame_pattern)
      )


      ffmpeg_status <- tryCatch(

        system2(
          command = ffmpeg_path,
          args = ffmpeg_args
        ),

        error = function(e) {

          warning(
            "FFmpeg failed for:\n",
            source_file,
            "\n",
            conditionMessage(e)
          )

          return(999L)
        }
      )


      if (
        ffmpeg_status != 0
      ) {

        warning(
          "FFmpeg failed for:\n",
          source_file,
          "\nExit status: ",
          ffmpeg_status
        )

        next
      }


      # ======================================================
      # 17. FIND GENERATED FRAMES
      # ======================================================

      frames <- list.files(
        output_dir,
        pattern = paste0(
          "^",
          video_name,
          "_frame_[0-9]+\\.jpg$"
        ),
        full.names = TRUE
      )

      frames <- sort(
        frames
      )

      n_frames <-
        length(frames)


      if (
        n_frames == 0
      ) {

        warning(
          "No frames generated for:\n",
          source_file
        )

        next
      }


      # ======================================================
      # 18. CALCULATE FRAME DATETIME
      # ======================================================

      # Example:
      #
      # fps = 0.5
      # interval = 1 / 0.5 = 2 seconds
      #
      # frame 1 = video_datetime + 0 sec
      # frame 2 = video_datetime + 2 sec
      # frame 3 = video_datetime + 4 sec
      #
      # etc.

      frame_interval_sec <-
        1 / fps

      frame_number <-
        seq_len(
          n_frames
        )

      frame_time_sec <-
        (frame_number - 1) *
        frame_interval_sec

      frame_datetime <-
        video_datetime +
        frame_time_sec


      # ======================================================
      # 19. FRAME ID
      # ======================================================

      frame_ids <- sprintf(
        "%s_%06d",
        video_name,
        frame_number
      )


      # ======================================================
      # 20. SOURCE FPS
      # ======================================================

      # IMPORTANT:
      # ExifTool field is VideoFrameRate#

      source_fps <- NA_real_

      if (
        "VideoFrameRate#" %in%
        names(src)
      ) {

        source_fps <-
          suppressWarnings(
            as.numeric(
              src$`VideoFrameRate#`[1]
            )
          )
      }


      # ======================================================
      # 21. IMAGE DIMENSIONS
      # ======================================================

      image_width <- NA_real_
      image_height <- NA_real_

      if (
        "ImageWidth" %in% names(src)
      ) {

        image_width <-
          suppressWarnings(
            as.numeric(
              src$ImageWidth[1]
            )
          )
      }

      if (
        "ImageHeight" %in% names(src)
      ) {

        image_height <-
          suppressWarnings(
            as.numeric(
              src$ImageHeight[1]
            )
          )
      }


      # ======================================================
      # 22. CREATE FRAME METADATA
      # ======================================================

      video_frame_metadata <- data.frame(

        frame_id =
          frame_ids,

        camera_id =
          rep(
            camera_id,
            n_frames
          ),

        frame_file =
          basename(
            frames
          ),

        frame_path =
          normalizePath(
            frames,
            winslash = "/",
            mustWork = FALSE
          ),

        source_file =
          rep(
            source_file,
            n_frames
          ),

        source_relative_path =
          rep(
            relative_path,
            n_frames
          ),

        media_type =
          rep(
            "video",
            n_frames
          ),

        frame_number =
          frame_number,

        frame_time_sec =
          frame_time_sec,

        video_datetime =
          rep(
            video_datetime,
            n_frames
          ),

        datetime =
          frame_datetime,

        datetime_source =
          rep(
            datetime_source,
            n_frames
          ),

        duration_sec =
          rep(
            duration_sec,
            n_frames
          ),

        source_fps =
          rep(
            source_fps,
            n_frames
          ),

        image_width =
          rep(
            image_width,
            n_frames
          ),

        image_height =
          rep(
            image_height,
            n_frames
          ),

        detection_type =
          rep(
            NA_character_,
            n_frames
          ),

        confidence =
          rep(
            NA_real_,
            n_frames
          ),

        CI =
          rep(
            NA_real_,
            n_frames
          ),

        bbox_x =
          rep(
            NA_real_,
            n_frames
          ),

        bbox_y =
          rep(
            NA_real_,
            n_frames
          ),

        bbox_width =
          rep(
            NA_real_,
            n_frames
          ),

        bbox_height =
          rep(
            NA_real_,
            n_frames
          ),

        stringsAsFactors =
          FALSE
      )


      # ------------------------------------------------------
      # Add video frames to result
      # ------------------------------------------------------

      result_index <-
        result_index + 1

      all_frame_metadata[[result_index]] <-
        video_frame_metadata


      message(
        "    Frames: ",
        n_frames
      )
    }
  }


  # ==========================================================
  # 23. REMOVE EMPTY RESULTS
  # ==========================================================

  all_frame_metadata <-
    all_frame_metadata[
      !vapply(
        all_frame_metadata,
        is.null,
        logical(1)
      )
    ]


  if (
    length(all_frame_metadata) == 0
  ) {

    stop(
      "No frame metadata were generated."
    )
  }


  # ==========================================================
  # 24. COMBINE FRAME METADATA
  # ==========================================================

  frame_metadata <-
    do.call(
      rbind,
      all_frame_metadata
    )

  rownames(
    frame_metadata
  ) <- NULL


  # ==========================================================
  # 25. SAVE MASTER FRAME METADATA
  # ==========================================================

  metadata_output <- file.path(
    metadata_path,
    "frame_metadata.csv"
  )

  write.csv(
    frame_metadata,
    metadata_output,
    row.names = FALSE,
    na = ""
  )


  # ==========================================================
  # 26. SAVE SOURCE MEDIA METADATA
  # ==========================================================

  source_metadata_output <- file.path(
    metadata_path,
    "source_media_metadata.csv"
  )

  write.csv(
    source_metadata,
    source_metadata_output,
    row.names = FALSE,
    na = ""
  )


  # ==========================================================
  # 27. EXTRACTION RUN INFORMATION
  # ==========================================================

  ended <- Sys.time()

  extraction_info <- data.frame(

    datetime =
      Sys.time(),

    project =
      normalizePath(
        project,
        winslash = "/",
        mustWork = FALSE
      ),

    raw_path =
      raw_path,

    frame_output =
      frame_output,

    n_media =
      length(media_files),

    n_photo =
      n_photo,

    n_video =
      n_video,

    n_frames =
      nrow(frame_metadata),

    extraction_fps =
      fps,

    frame_interval_sec =
      1 / fps,

    min_video_size_mb =
      min_video_size_mb,

    min_video_duration_sec =
      min_video_duration_sec,

    overwrite =
      overwrite,

    processing_time_minutes =
      as.numeric(
        difftime(
          ended,
          started,
          units = "mins"
        )
      ),

    stringsAsFactors =
      FALSE
  )


  write.csv(
    extraction_info,
    file.path(
      metadata_path,
      "media_extraction_run.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # 28. SUMMARY
  # ==========================================================

  n_photo_output <-
    sum(
      frame_metadata$media_type ==
        "photo"
    )

  n_video_frames <-
    sum(
      frame_metadata$media_type ==
        "video"
    )


  message("")
  message("==========================================")
  message("Media extraction completed")
  message("==========================================")

  message(
    "RAW media          : ",
    length(media_files)
  )

  message(
    "Photos              : ",
    n_photo_output
  )

  message(
    "Video frames        : ",
    n_video_frames
  )

  message(
    "Total frame records : ",
    nrow(frame_metadata)
  )

  message(
    "Extraction FPS      : ",
    fps
  )

  message(
    "Frame interval      : ",
    round(
      1 / fps,
      3
    ),
    " seconds"
  )

  message(
    "Frame metadata      : ",
    metadata_output
  )

  message(
    "Source metadata     : ",
    source_metadata_output
  )

  message(
    "Processing time     : ",
    round(
      as.numeric(
        difftime(
          ended,
          started,
          units = "mins"
        )
      ),
      2
    ),
    " minutes"
  )

  message("")


  # ==========================================================
  # 29. RETURN
  # ==========================================================

  invisible(
    frame_metadata
  )
}
