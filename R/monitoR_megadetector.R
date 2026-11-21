#' Run MegaDetector and extract animal frames
#'
#' Runs MegaDetector on all camera folders in a monitoR project,
#' creates simplified frame-level detection metadata, and exports
#' frames containing animals to the 03_ANIMAL directory.
#'
#' MegaDetector raw JSON results are retained for provenance.
#'
#' @param project Character. Path to a monitoR project.
#' @param python_path Character. Path to Python executable.
#' @param detector_script Character. Path to
#'   run_detector_batch.py.
#' @param model_path Character. Path to MegaDetector model.
#' @param threshold Numeric. MegaDetector confidence threshold.
#'   Default is 0.2.
#' @param overwrite Logical. Whether to rerun MegaDetector and
#'   overwrite existing outputs. Default is FALSE.
#' @param draw_bbox Logical. Whether to draw animal bounding boxes.
#'   Default is TRUE.
#' @param label Logical. Whether to draw confidence labels.
#'   Default is TRUE.
#'
#' @return Invisibly returns a data.frame containing
#'   frame-level MegaDetector metadata.
#'
#' @export
monitoR_megadetector <- function(
    project,
    python_path,
    detector_script,
    model_path,
    threshold = 0.2,
    overwrite = FALSE,
    draw_bbox = TRUE,
    label = TRUE
) {

  # ==========================================================
  # 1. CHECK ARGUMENTS
  # ==========================================================

  if (
    !is.numeric(threshold) ||
    length(threshold) != 1 ||
    is.na(threshold) ||
    threshold < 0 ||
    threshold > 1
  ) {

    stop(
      "'threshold' must be a single numeric value between 0 and 1."
    )

  }


  if (
    !is.logical(overwrite) ||
    length(overwrite) != 1 ||
    is.na(overwrite)
  ) {

    stop(
      "'overwrite' must be TRUE or FALSE."
    )

  }


  if (
    !is.logical(draw_bbox) ||
    length(draw_bbox) != 1 ||
    is.na(draw_bbox)
  ) {

    stop(
      "'draw_bbox' must be TRUE or FALSE."
    )

  }


  if (
    !is.logical(label) ||
    length(label) != 1 ||
    is.na(label)
  ) {

    stop(
      "'label' must be TRUE or FALSE."
    )

  }


  # ==========================================================
  # 2. CHECK REQUIRED PACKAGES
  # ==========================================================

  if (
    !requireNamespace(
      "jsonlite",
      quietly = TRUE
    )
  ) {

    stop(
      "Package 'jsonlite' is required.\n",
      "Install using install.packages('jsonlite')."
    )

  }


  if (
    !requireNamespace(
      "jpeg",
      quietly = TRUE
    )
  ) {

    stop(
      "Package 'jpeg' is required.\n",
      "Install using install.packages('jpeg')."
    )

  }


  # ==========================================================
  # 3. READ PROJECT CONFIGURATION
  # ==========================================================

  config <- monitoR_config(project)

  frame_dir <- config$frame_output
  animal_dir <- config$animal_output
  metadata_dir <- config$metadata_path


  # ==========================================================
  # 4. CHECK PATHS
  # ==========================================================

  if (!dir.exists(frame_dir)) {

    stop(
      "Frame directory does not exist:\n",
      frame_dir
    )

  }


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


  # ==========================================================
  # 5. CREATE OUTPUT DIRECTORIES
  # ==========================================================

  dir.create(
    animal_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    metadata_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ==========================================================
  # 6. FIND CAMERA FOLDERS
  # ==========================================================

  camera_folders <- list.dirs(
    frame_dir,
    recursive = FALSE,
    full.names = TRUE
  )


  if (
    length(camera_folders) == 0
  ) {

    stop(
      "No camera folders found in:\n",
      frame_dir
    )

  }


  # ==========================================================
  # 7. INITIALIZE
  # ==========================================================

  all_frames <- list()

  started <- Sys.time()


  message("")
  message("---------------------------------------------")
  message("Running MegaDetector")
  message("---------------------------------------------")

  message(
    "Project   : ",
    project
  )

  message(
    "Threshold : ",
    threshold
  )

  message(
    "Cameras   : ",
    length(camera_folders)
  )


  # ==========================================================
  # 8. LOOP CAMERA
  # ==========================================================

  for (
    cam_i in seq_along(camera_folders)
  ) {

    cam_path <- camera_folders[cam_i]

    cam_id <- basename(cam_path)


    message("")
    message(
      "============================================="
    )

    message(
      "Camera ",
      cam_i,
      "/",
      length(camera_folders),
      ": ",
      cam_id
    )

    message(
      "============================================="
    )


    # --------------------------------------------------------
    # CREATE ANIMAL OUTPUT DIRECTORY
    # --------------------------------------------------------

    out_animal <- file.path(
      animal_dir,
      cam_id
    )


    dir.create(
      out_animal,
      recursive = TRUE,
      showWarnings = FALSE
    )


    # --------------------------------------------------------
    # MEGADETECTOR JSON
    # --------------------------------------------------------

    md_json <- file.path(
      cam_path,
      "results.json"
    )


    # --------------------------------------------------------
    # RUN MEGADETECTOR
    # --------------------------------------------------------

    if (
      !file.exists(md_json) ||
      overwrite
    ) {

      message(
        "Running MegaDetector..."
      )


      status <- system2(
        command = python_path,
        args = c(
          shQuote(detector_script),
          shQuote(model_path),
          shQuote(cam_path),
          shQuote(md_json),
          "--recursive",
          "--threshold",
          as.character(threshold)
        )
      )


      if (
        status != 0
      ) {

        warning(
          "MegaDetector failed for camera: ",
          cam_id
        )

        next

      }

    } else {

      message(
        "Existing results.json found."
      )

      message(
        "Using existing MegaDetector result."
      )

    }


    # --------------------------------------------------------
    # CHECK JSON
    # --------------------------------------------------------

    if (!file.exists(md_json)) {

      warning(
        "MegaDetector JSON was not created for camera: ",
        cam_id
      )

      next

    }


    # --------------------------------------------------------
    # READ JSON
    # --------------------------------------------------------

    md <- tryCatch(

      jsonlite::fromJSON(
        md_json,
        simplifyVector = FALSE
      ),

      error = function(e) {

        warning(
          "Could not read MegaDetector JSON for camera: ",
          cam_id,
          "\n",
          conditionMessage(e)
        )

        NULL

      }

    )


    if (is.null(md)) {

      next

    }


    # --------------------------------------------------------
    # CHECK IMAGES
    # --------------------------------------------------------

    if (
      is.null(md$images) ||
      length(md$images) == 0
    ) {

      warning(
        "No images found in MegaDetector result: ",
        cam_id
      )

      next

    }


    # ========================================================
    # LOOP FRAME
    # ========================================================

    for (
      img_i in seq_along(md$images)
    ) {

      img_info <- md$images[[img_i]]


      # ------------------------------------------------------
      # SOURCE IMAGE
      # ------------------------------------------------------

      src_file <- as.character(
        img_info$file
      )


      # ------------------------------------------------------
      # DETECTIONS
      # ------------------------------------------------------

      detections <- img_info$detections


      # ======================================================
      # 9A. BLANK FRAME
      # ======================================================

      if (
        is.null(detections) ||
        length(detections) == 0
      ) {

        temp <- data.frame(

          camera_id = cam_id,

          frame_file = basename(
            src_file
          ),

          frame_path = src_file,

          frame_class = "blank",

          animal_detected = FALSE,

          human_detected = FALSE,

          vehicle_detected = FALSE,

          n_animal = 0,

          n_human = 0,

          n_vehicle = 0,

          max_confidence = NA_real_,

          stringsAsFactors = FALSE

        )


        all_frames[[length(all_frames) + 1]] <- temp


        next

      }


      # ======================================================
      # 9B. EXTRACT CATEGORY
      # ======================================================

      category <- vapply(
        detections,
        function(x) {

          if (
            is.null(x$category)
          ) {

            return(NA_character_)

          }

          as.character(
            x$category
          )

        },
        character(1)
      )


      # ======================================================
      # 9C. EXTRACT CONFIDENCE
      # ======================================================

      confidence <- vapply(
        detections,
        function(x) {

          if (
            is.null(x$conf)
          ) {

            return(NA_real_)

          }

          suppressWarnings(
            as.numeric(
              x$conf
            )
          )

        },
        numeric(1)
      )


      # ======================================================
      # 9D. DETECTION SUMMARY
      # ======================================================

      has_animal <- any(
        category == "1",
        na.rm = TRUE
      )


      has_human <- any(
        category == "2",
        na.rm = TRUE
      )


      has_vehicle <- any(
        category == "3",
        na.rm = TRUE
      )


      n_animal <- sum(
        category == "1",
        na.rm = TRUE
      )


      n_human <- sum(
        category == "2",
        na.rm = TRUE
      )


      n_vehicle <- sum(
        category == "3",
        na.rm = TRUE
      )


      # ======================================================
      # 9E. FRAME CLASS
      # ======================================================

      frame_class <- if (
        has_animal
      ) {

        "animal"

      } else if (
        has_human
      ) {

        "human"

      } else if (
        has_vehicle
      ) {

        "vehicle"

      } else {

        "blank"

      }


      # ======================================================
      # 9F. MAX CONFIDENCE
      # ======================================================

      max_confidence <- if (
        all(is.na(confidence))
      ) {

        NA_real_

      } else {

        max(
          confidence,
          na.rm = TRUE
        )

      }


      # ======================================================
      # 9G. FRAME METADATA
      # ======================================================

      temp <- data.frame(

        camera_id = cam_id,

        frame_file = basename(
          src_file
        ),

        frame_path = src_file,

        frame_class = frame_class,

        animal_detected = has_animal,

        human_detected = has_human,

        vehicle_detected = has_vehicle,

        n_animal = n_animal,

        n_human = n_human,

        n_vehicle = n_vehicle,

        max_confidence = max_confidence,

        stringsAsFactors = FALSE

      )


      # IMPORTANT:
      # Add one row to the list.
      all_frames[[length(all_frames) + 1]] <- temp


      # ======================================================
      # 9H. EXPORT ONLY ANIMAL FRAMES
      # ======================================================

      animal_idx <- which(
        category == "1"
      )


      if (
        length(animal_idx) == 0
      ) {

        next

      }


      # ------------------------------------------------------
      # CHECK SOURCE IMAGE
      # ------------------------------------------------------

      if (
        !file.exists(src_file)
      ) {

        warning(
          "Source frame not found:\n",
          src_file
        )

        next

      }


      # ------------------------------------------------------
      # OUTPUT FILE
      # ------------------------------------------------------

      dst_file <- file.path(
        out_animal,
        basename(src_file)
      )


      if (
        file.exists(dst_file) &&
        !overwrite
      ) {

        next

      }


      # ======================================================
      # 9I. READ IMAGE
      # ======================================================

      img <- tryCatch(

        jpeg::readJPEG(
          src_file
        ),

        error = function(e) {

          warning(
            "Could not read image:\n",
            src_file,
            "\n",
            conditionMessage(e)
          )

          NULL

        }

      )


      if (
        is.null(img)
      ) {

        next

      }


      # ======================================================
      # 9J. IMAGE DIMENSIONS
      # ======================================================

      img_h <- dim(img)[1]

      img_w <- dim(img)[2]


      # ======================================================
      # 9K. CREATE OUTPUT IMAGE
      # ======================================================

      grDevices::jpeg(

        filename = dst_file,

        width = img_w,

        height = img_h,

        quality = 100

      )


      graphics::par(

        mar = c(
          0,
          0,
          0,
          0
        ),

        xaxs = "i",

        yaxs = "i"

      )


      # ------------------------------------------------------
      # CREATE PLOT
      # ------------------------------------------------------

      graphics::plot(

        c(
          0,
          img_w
        ),

        c(
          0,
          img_h
        ),

        type = "n",

        axes = FALSE,

        xlab = "",

        ylab = "",

        asp = 1

      )


      # ------------------------------------------------------
      # DRAW ORIGINAL IMAGE
      # ------------------------------------------------------

      graphics::rasterImage(

        img,

        0,

        0,

        img_w,

        img_h

      )


      # ======================================================
      # 9L. DRAW ANIMAL BOUNDING BOXES
      # ======================================================

      if (
        draw_bbox
      ) {

        for (
          det in detections
        ) {

          # --------------------------------------------------
          # ONLY ANIMAL
          # --------------------------------------------------

          if (
            is.null(det$category) ||
            as.character(det$category) != "1"
          ) {

            next

          }


          # --------------------------------------------------
          # CONFIDENCE
          # --------------------------------------------------

          det_conf <- suppressWarnings(
            as.numeric(
              det$conf
            )
          )


          # --------------------------------------------------
          # THRESHOLD
          # --------------------------------------------------

          if (
            is.na(det_conf) ||
            det_conf < threshold
          ) {

            next

          }


          # --------------------------------------------------
          # BOUNDING BOX
          # --------------------------------------------------

          if (
            is.null(det$bbox) ||
            length(det$bbox) != 4
          ) {

            next

          }


          bbox <- det$bbox


          # --------------------------------------------------
          # NORMALIZED COORDINATES
          # --------------------------------------------------

          x <- suppressWarnings(
            as.numeric(
              bbox[[1]]
            )
          )


          y <- suppressWarnings(
            as.numeric(
              bbox[[2]]
            )
          )


          w <- suppressWarnings(
            as.numeric(
              bbox[[3]]
            )
          )


          h <- suppressWarnings(
            as.numeric(
              bbox[[4]]
            )
          )


          # --------------------------------------------------
          # CHECK BBOX
          # --------------------------------------------------

          if (
            any(
              is.na(
                c(
                  x,
                  y,
                  w,
                  h
                )
              )
            )
          ) {

            next

          }


          # ==================================================
          # CONVERT NORMALIZED COORDINATES TO PIXELS
          # ==================================================

          x1 <- x * img_w

          y1 <- y * img_h

          x2 <- (
            x + w
          ) * img_w

          y2 <- (
            y + h
          ) * img_h


          # --------------------------------------------------
          # FLIP Y-AXIS
          # --------------------------------------------------

          y1_plot <- img_h - y1

          y2_plot <- img_h - y2


          # ==================================================
          # DRAW BOX
          # ==================================================

          graphics::rect(

            xleft = x1,

            ybottom = y2_plot,

            xright = x2,

            ytop = y1_plot,

            border = "red",

            lwd = 4

          )


          # ==================================================
          # DRAW LABEL
          # ==================================================

          if (
            label
          ) {

            graphics::text(

              x = x1,

              y = y1_plot + 20,

              labels = paste0(

                "Animal ",

                sprintf(
                  "%.2f",
                  det_conf
                )

              ),

              col = "yellow",

              font = 2,

              cex = 1.2,

              pos = 4

            )

          }

        }

      }


      # ======================================================
      # 9M. CLOSE JPEG DEVICE
      # ======================================================

      grDevices::dev.off()

    }

  }


  # ==========================================================
  # 10. COMBINE FRAME METADATA
  # ==========================================================

  if (
    length(all_frames) == 0
  ) {

    warning(
      "No MegaDetector frame metadata was generated."
    )

    return(
      invisible(
        data.frame()
      )
    )

  }


  metadata_md <- do.call(
    rbind,
    all_frames
  )


  rownames(
    metadata_md
  ) <- NULL


  # ==========================================================
  # 11. SAVE MEGADETECTOR METADATA
  # ==========================================================

  metadata_md_file <- file.path(

    metadata_dir,

    "megadetector_metadata.csv"

  )


  write.csv(

    metadata_md,

    metadata_md_file,

    row.names = FALSE

  )


  # ==========================================================
  # 12. MERGE WITH FRAME METADATA
  # ==========================================================

  frame_metadata_file <- file.path(

    metadata_dir,

    "frame_metadata.csv"

  )


  if (
    file.exists(
      frame_metadata_file
    )
  ) {

    frame_metadata <- read.csv(

      frame_metadata_file,

      stringsAsFactors = FALSE,

      check.names = FALSE

    )


    # --------------------------------------------------------
    # REMOVE frame_path FROM MEGADETECTOR TABLE
    # --------------------------------------------------------

    metadata_md_merge <- metadata_md[

      ,

      setdiff(

        names(metadata_md),

        "frame_path"

      ),

      drop = FALSE

    ]


    # --------------------------------------------------------
    # REMOVE OLD MEGADETECTOR COLUMNS
    # --------------------------------------------------------

    md_columns <- setdiff(

      names(metadata_md_merge),

      c(

        "camera_id",

        "frame_file"

      )

    )


    frame_metadata <- frame_metadata[

      ,

      setdiff(

        names(frame_metadata),

        md_columns

      ),

      drop = FALSE

    ]


    # --------------------------------------------------------
    # LEFT JOIN
    # --------------------------------------------------------

    frame_metadata_updated <- merge(

      frame_metadata,

      metadata_md_merge,

      by = c(

        "camera_id",

        "frame_file"

      ),

      all.x = TRUE,

      sort = FALSE

    )


    # --------------------------------------------------------
    # SAVE UPDATED FRAME METADATA
    # --------------------------------------------------------

    frame_metadata_updated_file <- file.path(

      metadata_dir,

      "frame_metadata_updated.csv"

    )


    write.csv(

      frame_metadata_updated,

      frame_metadata_updated_file,

      row.names = FALSE

    )

  } else {

    warning(

      "frame_metadata.csv not found.\n",

      "MegaDetector metadata was saved, but no merge was performed."

    )

  }


  # ==========================================================
  # 13. SAVE RUN INFORMATION
  # ==========================================================

  ended <- Sys.time()


  run_file <- file.path(

    metadata_dir,

    "megadetector_run.csv"

  )


  run_info <- data.frame(

    run_datetime = format(

      ended,

      "%Y-%m-%d %H:%M:%S"

    ),

    project = project,

    threshold = threshold,

    overwrite = overwrite,

    draw_bbox = draw_bbox,

    label = label,

    python_path = python_path,

    detector_script = detector_script,

    model_path = model_path,

    n_cameras = length(

      camera_folders

    ),

    n_frames = nrow(

      metadata_md

    ),

    n_animal_frames = sum(

      metadata_md$animal_detected,

      na.rm = TRUE

    ),

    n_human_frames = sum(

      metadata_md$human_detected,

      na.rm = TRUE

    ),

    n_vehicle_frames = sum(

      metadata_md$vehicle_detected,

      na.rm = TRUE

    ),

    duration_minutes = as.numeric(

      difftime(

        ended,

        started,

        units = "mins"

      )

    ),

    stringsAsFactors = FALSE

  )


  write.csv(

    run_info,

    run_file,

    row.names = FALSE

  )


  # ==========================================================
  # 14. SUMMARY
  # ==========================================================

  message("")
  message("---------------------------------------------")
  message("MegaDetector completed")
  message("---------------------------------------------")

  message(
    "Threshold       : ",
    threshold
  )

  message(
    "Frames processed : ",
    nrow(
      metadata_md
    )
  )

  message(
    "Animal frames    : ",
    sum(
      metadata_md$animal_detected,
      na.rm = TRUE
    )
  )

  message(
    "Human frames     : ",
    sum(
      metadata_md$human_detected,
      na.rm = TRUE
    )
  )

  message(
    "Vehicle frames   : ",
    sum(
      metadata_md$vehicle_detected,
      na.rm = TRUE
    )
  )

  message(
    "Animal output    : ",
    animal_dir
  )

  message(
    "Metadata output  : ",
    metadata_md_file
  )

  message(
    "Duration         : ",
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


  # ==========================================================
  # 15. RETURN
  # ==========================================================

  invisible(
    metadata_md
  )

}
