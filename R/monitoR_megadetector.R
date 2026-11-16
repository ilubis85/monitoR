#' Run MegaDetector on camera-trap frames
#'
#' Runs MegaDetector on images listed in `frame_metadata.csv`,
#' parses the MegaDetector JSON output, creates detection-level
#' metadata, updates frame-level metadata, and optionally creates
#' annotated images with bounding boxes.
#'
#' @param project Character. Path to a monitoR project.
#' @param python_path Character. Path to the Python executable.
#' @param detector_script Character. Path to the MegaDetector Python script.
#' @param model_path Character. Path to the MegaDetector model.
#' @param threshold Numeric. Detection confidence threshold between 0 and 1.
#' @param annotate Logical. Whether to create annotated images with
#'   MegaDetector bounding boxes.
#' @param overwrite Logical. Whether to overwrite existing MegaDetector
#'   results.
#'
#' @return Invisibly returns a list containing frame-level metadata,
#'   detection-level metadata, and run metadata.
#'
#' @details
#' MegaDetector produces detections at the broad category level:
#' animal, person, and vehicle. It does not identify species.
#'
#' The function creates:
#'
#' \itemize{
#'   \item `detection_metadata.csv`: one row per detection.
#'   \item `frame_metadata_updated.csv`: one row per frame.
#'   \item `megadetector_results.json`: raw MegaDetector output.
#'   \item `megadetector_image_list.txt`: image list submitted to MegaDetector.
#'   \item `megadetector_run.csv`: processing information.
#'   \item annotated images in `03_ANIMAL/` when `annotate = TRUE`.
#' }
#'
#' @export
monitoR_megadetector <- function(
    project,
    python_path,
    detector_script,
    model_path,
    threshold = 0.1,
    annotate = TRUE,
    overwrite = FALSE
) {

  # ============================================================
  # 1. CHECK INPUTS
  # ============================================================

  if (
    !is.numeric(threshold) ||
    length(threshold) != 1 ||
    is.na(threshold) ||
    threshold < 0 ||
    threshold > 1
  ) {

    stop(
      "`threshold` must be a single numeric value between 0 and 1."
    )
  }

  if (
    !is.logical(annotate) ||
    length(annotate) != 1 ||
    is.na(annotate)
  ) {

    stop(
      "`annotate` must be TRUE or FALSE."
    )
  }

  if (
    !is.logical(overwrite) ||
    length(overwrite) != 1 ||
    is.na(overwrite)
  ) {

    stop(
      "`overwrite` must be TRUE or FALSE."
    )
  }

  # ============================================================
  # 2. CHECK PROJECT
  # ============================================================

  if (!dir.exists(project)) {

    stop(
      "Project directory does not exist:\n",
      project
    )
  }

  # ============================================================
  # 3. CHECK PYTHON / MEGADETECTOR FILES
  # ============================================================

  if (!file.exists(python_path)) {

    stop(
      "Python executable not found:\n",
      python_path
    )
  }

  if (!file.exists(detector_script)) {

    stop(
      "MegaDetector detector script not found:\n",
      detector_script
    )
  }

  if (!file.exists(model_path)) {

    stop(
      "MegaDetector model not found:\n",
      model_path
    )
  }

  # ============================================================
  # 4. CHECK REQUIRED R PACKAGES
  # ============================================================

  if (!requireNamespace(
    "jsonlite",
    quietly = TRUE
  )) {

    stop(
      "Package `jsonlite` is required.\n",
      "Install using install.packages('jsonlite')."
    )
  }

  if (
    annotate &&
    !requireNamespace(
      "magick",
      quietly = TRUE
    )
  ) {

    stop(
      "Package `magick` is required when `annotate = TRUE`.\n",
      "Install using install.packages('magick')."
    )
  }

  # ============================================================
  # 5. READ PROJECT CONFIGURATION
  # ============================================================

  config <- monitoR_config(
    project
  )

  metadata_dir <- config$metadata_path

  if (!dir.exists(metadata_dir)) {

    dir.create(
      metadata_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }

  # ============================================================
  # 6. DEFINE FILE PATHS
  # ============================================================

  frame_metadata_file <- file.path(
    metadata_dir,
    "frame_metadata.csv"
  )

  frame_metadata_updated_file <- file.path(
    metadata_dir,
    "frame_metadata_updated.csv"
  )

  detection_metadata_file <- file.path(
    metadata_dir,
    "detection_metadata.csv"
  )

  json_output <- file.path(
    metadata_dir,
    "megadetector_results.json"
  )

  image_list_file <- file.path(
    metadata_dir,
    "megadetector_image_list.txt"
  )

  run_metadata_file <- file.path(
    metadata_dir,
    "megadetector_run.csv"
  )

  # ============================================================
  # 7. DEFINE ANNOTATION DIRECTORY
  # ============================================================

  annotation_dir <- file.path(
    project,
    "03_ANIMAL"
  )

  if (
    annotate &&
    !dir.exists(annotation_dir)
  ) {

    dir.create(
      annotation_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }

  # ============================================================
  # 8. CHECK FRAME METADATA
  # ============================================================

  if (!file.exists(frame_metadata_file)) {

    stop(
      "Frame metadata not found:\n",
      frame_metadata_file,
      "\n\n",
      "Please run monitoR_extract_media() first."
    )
  }

  frame_metadata <- read.csv(
    frame_metadata_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  # ============================================================
  # 9. CHECK REQUIRED COLUMNS
  # ============================================================

  required_columns <- c(
    "frame_id",
    "frame_path",
    "camera_id",
    "datetime"
  )

  missing_columns <- setdiff(
    required_columns,
    names(frame_metadata)
  )

  if (
    length(missing_columns) > 0
  ) {

    stop(
      "The following required columns are missing from ",
      "frame_metadata.csv:\n",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  }

  # ============================================================
  # 10. NORMALIZE IMAGE PATH
  # ============================================================

  frame_metadata$frame_path <- normalizePath(
    frame_metadata$frame_path,
    winslash = "/",
    mustWork = FALSE
  )

  # ============================================================
  # 11. CHECK IMAGE FILES
  # ============================================================

  image_exists <- file.exists(
    frame_metadata$frame_path
  )

  n_missing_images <- sum(
    !image_exists
  )

  if (
    n_missing_images > 0
  ) {

    warning(
      n_missing_images,
      " image file(s) listed in frame_metadata.csv ",
      "could not be found."
    )
  }

  frame_metadata <- frame_metadata[
    image_exists,
    ,
    drop = FALSE
  ]

  if (
    nrow(frame_metadata) == 0
  ) {

    stop(
      "No valid image files were found."
    )
  }

  # ============================================================
  # 12. CHECK EXISTING MEGADETECTOR RESULT
  # ============================================================

  if (
    file.exists(json_output) &&
    !overwrite
  ) {

    stop(
      "MegaDetector JSON output already exists:\n",
      json_output,
      "\n\n",
      "Use `overwrite = TRUE` to run MegaDetector again."
    )
  }

  # ============================================================
  # 13. CREATE IMAGE LIST
  # ============================================================

  image_paths <- frame_metadata$frame_path

  writeLines(
    image_paths,
    con = image_list_file,
    useBytes = TRUE
  )

  # ============================================================
  # 14. RUN MEGADETECTOR
  # ============================================================

  message("")
  message("---------------------------------------------")
  message("Running MegaDetector")
  message("---------------------------------------------")

  message(
    "Number of images : ",
    length(image_paths)
  )

  message(
    "Threshold        : ",
    threshold
  )

  message(
    "Annotation       : ",
    annotate
  )

  message(
    "Python           : ",
    python_path
  )

  message(
    "Detector script  : ",
    detector_script
  )

  message(
    "Model            : ",
    model_path
  )

  started <- Sys.time()

  # ============================================================
  # MEGADETECTOR ARGUMENTS
  # ============================================================

  md_args <- c(
    detector_script,
    model_path,
    image_list_file,
    json_output,
    "--threshold",
    as.character(threshold)
  )

  # ============================================================
  # RUN PYTHON
  # ============================================================

  status <- system2(
    command = python_path,
    args = md_args
  )

  ended <- Sys.time()

  # ============================================================
  # 15. CHECK MEGADETECTOR RESULT
  # ============================================================

  if (
    status != 0 ||
    !file.exists(json_output)
  ) {

    stop(
      "MegaDetector failed.\n",
      "Exit status: ",
      status,
      "\n\n",
      "Please verify the Python environment and ",
      "MegaDetector command."
    )
  }

  message("")
  message(
    "MegaDetector completed successfully."
  )

  # ============================================================
  # 16. READ MEGADETECTOR JSON
  # ============================================================

  md_results <- jsonlite::fromJSON(
    json_output,
    simplifyVector = FALSE
  )

  # ============================================================
  # 17. CHECK JSON STRUCTURE
  # ============================================================

  if (
    is.null(md_results$images)
  ) {

    stop(
      "MegaDetector JSON does not contain an `images` object."
    )
  }

  md_images <- md_results$images

  # ============================================================
  # 18. INITIALIZE DETECTION LIST
  # ============================================================

  detection_list <- list()

  detection_columns <- c(
    "frame_id",
    "image_path",
    "detection_id",
    "category",
    "confidence",
    "bbox_x",
    "bbox_y",
    "bbox_width",
    "bbox_height"
  )

  # ============================================================
  # 19. LOOP THROUGH MEGADETECTOR IMAGES
  # ============================================================

  for (
    i in seq_along(md_images)
  ) {

    image_result <- md_images[[i]]

    # ----------------------------------------------------------
    # Get image path
    # ----------------------------------------------------------

    image_file <- image_result$file

    if (
      is.null(image_file) ||
      length(image_file) == 0
    ) {

      next
    }

    image_file <- normalizePath(
      image_file,
      winslash = "/",
      mustWork = FALSE
    )

    # ----------------------------------------------------------
    # Match image with frame metadata
    # ----------------------------------------------------------

    match_index <- match(
      image_file,
      frame_metadata$frame_path
    )

    # ----------------------------------------------------------
    # Fallback: basename matching
    # ----------------------------------------------------------

    if (
      is.na(match_index)
    ) {

      match_index <- match(
        basename(image_file),
        basename(frame_metadata$frame_path)
      )
    }

    # ----------------------------------------------------------
    # Skip if image cannot be matched
    # ----------------------------------------------------------

    if (
      is.na(match_index)
    ) {

      warning(
        "Could not match MegaDetector image to ",
        "frame_metadata:\n",
        image_file
      )

      next
    }

    # ----------------------------------------------------------
    # Frame ID
    # ----------------------------------------------------------

    current_frame_id <- frame_metadata$frame_id[
      match_index
    ]

    # ----------------------------------------------------------
    # Camera ID
    # ----------------------------------------------------------

    current_camera_id <- frame_metadata$camera_id[
      match_index
    ]

    # ==========================================================
    # 20. GET DETECTIONS
    # ==========================================================

    detections <- image_result$detections

    # ----------------------------------------------------------
    # No detections
    # ----------------------------------------------------------

    if (
      is.null(detections) ||
      length(detections) == 0
    ) {

      next
    }

    # ==========================================================
    # 21. DRAW ANIMAL BOUNDING BOXES
    # ==========================================================

    if (
      annotate
    ) {

      # --------------------------------------------------------
      # Select animal detections only
      # Category 1 = animal
      # --------------------------------------------------------

      animal_detections <- Filter(
        function(x) {

          if (
            is.null(x$category)
          ) {

            return(FALSE)
          }

          as.character(
            x$category
          ) == "1"
        },
        detections
      )

      # --------------------------------------------------------
      # Draw only if animals were detected
      # --------------------------------------------------------

      if (
        length(animal_detections) > 0
      ) {

        annotation_camera_dir <- file.path(
          annotation_dir,
          current_camera_id
        )

        if (
          !dir.exists(
            annotation_camera_dir
          )
        ) {

          dir.create(
            annotation_camera_dir,
            recursive = TRUE,
            showWarnings = FALSE
          )
        }

        output_image <- file.path(
          annotation_camera_dir,
          basename(image_file)
        )

        monitoR_draw_bboxes(
          image_path = image_file,
          output_path = output_image,
          detections = animal_detections
        )
      }
    }

    # ==========================================================
    # 22. EXTRACT DETECTION INFORMATION
    # ==========================================================

    for (
      j in seq_along(detections)
    ) {

      detection <- detections[[j]]

      # --------------------------------------------------------
      # Category
      # --------------------------------------------------------

      category <- NA_character_

      if (
        !is.null(detection$category)
      ) {

        category <- as.character(
          detection$category
        )
      }

      # --------------------------------------------------------
      # Confidence
      # --------------------------------------------------------

      confidence <- NA_real_

      if (
        !is.null(detection$conf)
      ) {

        confidence <- as.numeric(
          detection$conf
        )

      } else if (
        !is.null(detection$confidence)
      ) {

        confidence <- as.numeric(
          detection$confidence
        )
      }

      # --------------------------------------------------------
      # Bounding box
      # --------------------------------------------------------

      bbox_x <- NA_real_
      bbox_y <- NA_real_
      bbox_width <- NA_real_
      bbox_height <- NA_real_

      if (
        !is.null(detection$bbox)
      ) {

        bbox <- as.numeric(
          unlist(
            detection$bbox
          )
        )

        if (
          length(bbox) == 4
        ) {

          bbox_x <- bbox[1]
          bbox_y <- bbox[2]
          bbox_width <- bbox[3]
          bbox_height <- bbox[4]
        }
      }

      # ========================================================
      # CREATE DETECTION RECORD
      # ========================================================

      detection_record <- data.frame(

        frame_id = as.character(
          current_frame_id
        ),

        image_path = as.character(
          image_file
        ),

        detection_id = as.integer(
          j
        ),

        category = as.character(
          category
        ),

        confidence = as.numeric(
          confidence
        ),

        bbox_x = as.numeric(
          bbox_x
        ),

        bbox_y = as.numeric(
          bbox_y
        ),

        bbox_width = as.numeric(
          bbox_width
        ),

        bbox_height = as.numeric(
          bbox_height
        ),

        stringsAsFactors = FALSE
      )

      # --------------------------------------------------------
      # Add to detection list
      # --------------------------------------------------------

      detection_list[[length(detection_list) + 1]] <- detection_record
    }
  }

  # ============================================================
  # 23. COMBINE DETECTIONS
  # ============================================================

  if (
    length(detection_list) > 0
  ) {

    detection_list <- lapply(
      detection_list,
      function(x) {

        # ------------------------------------------------------
        # Add missing columns
        # ------------------------------------------------------

        missing_cols <- setdiff(
          detection_columns,
          names(x)
        )

        if (
          length(missing_cols) > 0
        ) {

          for (
            col in missing_cols
          ) {

            x[[col]] <- NA
          }
        }

        # ------------------------------------------------------
        # Keep required columns
        # ------------------------------------------------------

        x <- x[
          ,
          detection_columns,
          drop = FALSE
        ]

        # ------------------------------------------------------
        # Standardize types
        # ------------------------------------------------------

        x$frame_id <- as.character(
          x$frame_id
        )

        x$image_path <- as.character(
          x$image_path
        )

        x$detection_id <- as.integer(
          x$detection_id
        )

        x$category <- as.character(
          x$category
        )

        x$confidence <- as.numeric(
          x$confidence
        )

        x$bbox_x <- as.numeric(
          x$bbox_x
        )

        x$bbox_y <- as.numeric(
          x$bbox_y
        )

        x$bbox_width <- as.numeric(
          x$bbox_width
        )

        x$bbox_height <- as.numeric(
          x$bbox_height
        )

        x
      }
    )

    detection_metadata <- do.call(
      rbind,
      detection_list
    )

    rownames(
      detection_metadata
    ) <- NULL

  } else {

    # ----------------------------------------------------------
    # Empty detection table
    # ----------------------------------------------------------

    detection_metadata <- data.frame(

      frame_id = character(),

      image_path = character(),

      detection_id = integer(),

      category = character(),

      confidence = numeric(),

      bbox_x = numeric(),

      bbox_y = numeric(),

      bbox_width = numeric(),

      bbox_height = numeric(),

      stringsAsFactors = FALSE
    )
  }

  # ============================================================
  # 24. WRITE DETECTION METADATA
  # ============================================================

  write.csv(
    detection_metadata,
    detection_metadata_file,
    row.names = FALSE
  )

  # ============================================================
  # 25. CREATE FRAME-LEVEL METADATA
  # ============================================================

  frame_metadata_updated <- frame_metadata

  # ------------------------------------------------------------
  # Initialize fields
  # ------------------------------------------------------------

  frame_metadata_updated$n_detections <- 0L

  frame_metadata_updated$has_animal <- FALSE

  frame_metadata_updated$has_person <- FALSE

  frame_metadata_updated$has_vehicle <- FALSE

  frame_metadata_updated$megadetector_processed <- TRUE

  # ============================================================
  # 26. SUMMARIZE DETECTIONS
  # ============================================================

  if (
    nrow(detection_metadata) > 0
  ) {

    # ----------------------------------------------------------
    # Number of detections
    # ----------------------------------------------------------

    detection_count <- table(
      detection_metadata$frame_id
    )

    frame_match <- match(
      names(detection_count),
      frame_metadata_updated$frame_id
    )

    valid_match <- !is.na(
      frame_match
    )

    frame_metadata_updated$n_detections[
      frame_match[
        valid_match
      ]
    ] <- as.integer(
      detection_count[
        valid_match
      ]
    )

    # ----------------------------------------------------------
    # Animal
    # ----------------------------------------------------------

    animal_frames <- unique(
      detection_metadata$frame_id[
        detection_metadata$category == "1"
      ]
    )

    animal_match <- match(
      animal_frames,
      frame_metadata_updated$frame_id
    )

    valid_animal <- !is.na(
      animal_match
    )

    frame_metadata_updated$has_animal[
      animal_match[
        valid_animal
      ]
    ] <- TRUE

    # ----------------------------------------------------------
    # Person
    # ----------------------------------------------------------

    person_frames <- unique(
      detection_metadata$frame_id[
        detection_metadata$category == "2"
      ]
    )

    person_match <- match(
      person_frames,
      frame_metadata_updated$frame_id
    )

    valid_person <- !is.na(
      person_match
    )

    frame_metadata_updated$has_person[
      person_match[
        valid_person
      ]
    ] <- TRUE

    # ----------------------------------------------------------
    # Vehicle
    # ----------------------------------------------------------

    vehicle_frames <- unique(
      detection_metadata$frame_id[
        detection_metadata$category == "3"
      ]
    )

    vehicle_match <- match(
      vehicle_frames,
      frame_metadata_updated$frame_id
    )

    valid_vehicle <- !is.na(
      vehicle_match
    )

    frame_metadata_updated$has_vehicle[
      vehicle_match[
        valid_vehicle
      ]
    ] <- TRUE
  }

  # ============================================================
  # 27. WRITE UPDATED FRAME METADATA
  # ============================================================

  write.csv(
    frame_metadata_updated,
    frame_metadata_updated_file,
    row.names = FALSE
  )

  # ============================================================
  # 28. CREATE RUN METADATA
  # ============================================================

  run_metadata <- data.frame(

    run_datetime = format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S"
    ),

    project = normalizePath(
      project,
      winslash = "/",
      mustWork = FALSE
    ),

    python_path = normalizePath(
      python_path,
      winslash = "/",
      mustWork = FALSE
    ),

    detector_script = normalizePath(
      detector_script,
      winslash = "/",
      mustWork = FALSE
    ),

    model_path = normalizePath(
      model_path,
      winslash = "/",
      mustWork = FALSE
    ),

    threshold = threshold,

    annotate = annotate,

    n_images = nrow(
      frame_metadata
    ),

    n_detections = nrow(
      detection_metadata
    ),

    n_animals = sum(
      detection_metadata$category == "1",
      na.rm = TRUE
    ),

    n_persons = sum(
      detection_metadata$category == "2",
      na.rm = TRUE
    ),

    n_vehicles = sum(
      detection_metadata$category == "3",
      na.rm = TRUE
    ),

    start_time = format(
      started,
      "%Y-%m-%d %H:%M:%S"
    ),

    end_time = format(
      ended,
      "%Y-%m-%d %H:%M:%S"
    ),

    duration_seconds = as.numeric(
      difftime(
        ended,
        started,
        units = "secs"
      )
    ),

    exit_status = status,

    stringsAsFactors = FALSE
  )

  write.csv(
    run_metadata,
    run_metadata_file,
    row.names = FALSE
  )

  # ============================================================
  # 29. SUMMARY
  # ============================================================

  n_animal <- sum(
    detection_metadata$category == "1",
    na.rm = TRUE
  )

  n_person <- sum(
    detection_metadata$category == "2",
    na.rm = TRUE
  )

  n_vehicle <- sum(
    detection_metadata$category == "3",
    na.rm = TRUE
  )

  message("")
  message("---------------------------------------------")
  message("MegaDetector summary")
  message("---------------------------------------------")

  message(
    "Images processed : ",
    nrow(frame_metadata)
  )

  message(
    "Total detections : ",
    nrow(detection_metadata)
  )

  message(
    "Animal detections: ",
    n_animal
  )

  message(
    "Person detections: ",
    n_person
  )

  message(
    "Vehicle detections: ",
    n_vehicle
  )

  message(
    "Annotated images : ",
    annotate
  )

  if (annotate) {

    message(
      "Annotation folder : ",
      annotation_dir
    )
  }

  message(
    "Detection metadata: ",
    detection_metadata_file
  )

  message(
    "Frame metadata    : ",
    frame_metadata_updated_file
  )

  message(
    "JSON output       : ",
    json_output
  )

  message("---------------------------------------------")

  # ============================================================
  # 30. RETURN
  # ============================================================

  invisible(
    list(

      frame_metadata =
        frame_metadata_updated,

      detection_metadata =
        detection_metadata,

      json =
        json_output,

      run_metadata =
        run_metadata
    )
  )
}
