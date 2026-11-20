#' Draw MegaDetector bounding boxes on camera-trap images
#'
#' Reads MegaDetector detection metadata produced by
#' monitoR_megadetector() and creates annotated images.
#'
#' Original images are never modified.
#'
#' @param project Character. Path to a monitoR project.
#' @param threshold Numeric. Minimum MegaDetector confidence
#'   for a detection to be drawn.
#' @param overwrite Logical. Overwrite existing annotated images?
#' @param label Logical. Draw detection category and confidence?
#' @param line_width Numeric. Bounding box line width.
#' @param font_size Numeric. Label font size.
#'
#' @return Invisibly returns a data.frame containing annotation results.
#'
#' @export
monitoR_draw_bboxes <- function(
    project,
    threshold = 0.1,
    overwrite = FALSE,
    label = TRUE,
    line_width = 3,
    font_size = 18
) {

  # ---------------------------------------------------------
  # 1. CHECK ARGUMENTS
  # ---------------------------------------------------------

  if (!is.numeric(threshold) ||
      length(threshold) != 1 ||
      is.na(threshold) ||
      threshold < 0 ||
      threshold > 1) {

    stop(
      "'threshold' must be a single numeric value between 0 and 1."
    )
  }


  if (!is.numeric(line_width) ||
      length(line_width) != 1 ||
      is.na(line_width) ||
      line_width <= 0) {

    stop(
      "'line_width' must be a positive numeric value."
    )
  }


  if (!is.numeric(font_size) ||
      length(font_size) != 1 ||
      is.na(font_size) ||
      font_size <= 0) {

    stop(
      "'font_size' must be a positive numeric value."
    )
  }


  # ---------------------------------------------------------
  # 2. CHECK DEPENDENCY
  # ---------------------------------------------------------

  if (!requireNamespace("magick", quietly = TRUE)) {

    stop(
      "Package 'magick' is required.\n",
      "Install using install.packages('magick')."
    )
  }


  # ---------------------------------------------------------
  # 3. PROJECT CONFIGURATION
  # ---------------------------------------------------------

  config <- monitoR_config(project)

  metadata_dir <- config$metadata_path
  animal_dir   <- config$animal_output
  frame_dir    <- config$frame_output


  detection_file <- file.path(
    metadata_dir,
    "detection_metadata.csv"
  )

  frame_file <- file.path(
    metadata_dir,
    "frame_metadata_updated.csv"
  )


  # ---------------------------------------------------------
  # 4. CHECK METADATA FILES
  # ---------------------------------------------------------

  if (!file.exists(detection_file)) {

    stop(
      "detection_metadata.csv not found:\n",
      detection_file,
      "\nRun monitoR_megadetector() first."
    )
  }


  if (!file.exists(frame_file)) {

    stop(
      "frame_metadata_updated.csv not found:\n",
      frame_file,
      "\nRun monitoR_megadetector() first."
    )
  }


  # ---------------------------------------------------------
  # 5. READ METADATA
  # ---------------------------------------------------------

  detection <- read.csv(
    detection_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  frame <- read.csv(
    frame_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )


  # ---------------------------------------------------------
  # 6. CHECK REQUIRED DETECTION COLUMNS
  # ---------------------------------------------------------

  required_detection <- c(
    "frame_id",
    "bbox_x",
    "bbox_y",
    "bbox_width",
    "bbox_height"
  )


  missing_detection <- setdiff(
    required_detection,
    names(detection)
  )


  if (length(missing_detection) > 0) {

    stop(
      "Missing columns in detection_metadata.csv:\n",
      paste(
        missing_detection,
        collapse = ", "
      )
    )
  }


  # ---------------------------------------------------------
  # 7. CHECK REQUIRED FRAME COLUMNS
  # ---------------------------------------------------------

  required_frame <- c(
    "frame_id",
    "frame_path"
  )


  missing_frame <- setdiff(
    required_frame,
    names(frame)
  )


  if (length(missing_frame) > 0) {

    stop(
      "Missing columns in frame_metadata_updated.csv:\n",
      paste(
        missing_frame,
        collapse = ", "
      )
    )
  }


  # ---------------------------------------------------------
  # 8. STANDARDIZE CONFIDENCE COLUMN
  # ---------------------------------------------------------

  if ("confidence" %in% names(detection)) {

    detection$confidence <- suppressWarnings(
      as.numeric(
        detection$confidence
      )
    )

  } else if ("conf" %in% names(detection)) {

    detection$confidence <- suppressWarnings(
      as.numeric(
        detection$conf
      )
    )

  } else {

    stop(
      "No confidence column found in detection_metadata.csv.\n",
      "Expected either 'confidence' or 'conf'."
    )
  }


  # ---------------------------------------------------------
  # 9. FILTER BY CONFIDENCE THRESHOLD
  # ---------------------------------------------------------

  n_detection_original <- nrow(detection)


  detection <- detection[
    !is.na(detection$confidence) &
      detection$confidence >= threshold,
    ,
    drop = FALSE
  ]


  n_detection_filtered <- nrow(detection)


  if (nrow(detection) == 0) {

    warning(
      "No detections remain after applying threshold = ",
      threshold
    )

    return(
      invisible(data.frame())
    )
  }


  # ---------------------------------------------------------
  # 10. KEEP VALID BOUNDING BOXES
  # ---------------------------------------------------------

  detection <- detection[
    !is.na(detection$bbox_x) &
      !is.na(detection$bbox_y) &
      !is.na(detection$bbox_width) &
      !is.na(detection$bbox_height),
    ,
    drop = FALSE
  ]


  if (nrow(detection) == 0) {

    warning(
      "No valid bounding boxes remain after filtering."
    )

    return(
      invisible(data.frame())
    )
  }


  # ---------------------------------------------------------
  # 11. ADD FRAME PATH
  # ---------------------------------------------------------

  frame_lookup <- frame[
    !duplicated(frame$frame_id),
    c(
      "frame_id",
      "frame_path"
    ),
    drop = FALSE
  ]


  detection <- merge(
    detection,
    frame_lookup,
    by = "frame_id",
    all.x = TRUE,
    sort = FALSE
  )


  detection <- detection[
    !is.na(detection$frame_path) &
      detection$frame_path != "",
    ,
    drop = FALSE
  ]


  if (nrow(detection) == 0) {

    warning(
      "No detections have a valid frame_path."
    )

    return(
      invisible(data.frame())
    )
  }


  # ---------------------------------------------------------
  # 12. CREATE OUTPUT DIRECTORY
  # ---------------------------------------------------------

  dir.create(
    animal_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ---------------------------------------------------------
  # 13. CATEGORY LABEL
  # ---------------------------------------------------------

  if ("category" %in% names(detection)) {

    detection$category_label <- ifelse(
      as.character(detection$category) == "1",
      "Animal",
      ifelse(
        as.character(detection$category) == "2",
        "Person",
        ifelse(
          as.character(detection$category) == "3",
          "Vehicle",
          as.character(detection$category)
        )
      )
    )

  } else {

    detection$category_label <- "Detection"

  }


  # ---------------------------------------------------------
  # 14. UNIQUE FRAMES
  # ---------------------------------------------------------

  frame_ids <- unique(
    detection$frame_id
  )


  results <- vector(
    "list",
    length(frame_ids)
  )


  # ---------------------------------------------------------
  # 15. PROCESS EACH FRAME
  # ---------------------------------------------------------

  for (i in seq_along(frame_ids)) {

    current_id <- frame_ids[i]


    message(
      "[",
      i,
      "/",
      length(frame_ids),
      "] Drawing bbox: ",
      current_id
    )


    # -------------------------------------------------------
    # GET DETECTIONS FOR CURRENT FRAME
    # -------------------------------------------------------

    det <- detection[
      detection$frame_id == current_id,
      ,
      drop = FALSE
    ]


    image_path <- det$frame_path[1]


    # -------------------------------------------------------
    # CHECK IMAGE
    # -------------------------------------------------------

    if (!file.exists(image_path)) {

      warning(
        "Image not found: ",
        image_path
      )


      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "image_not_found",
        output_path = NA_character_,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      next
    }


    # -------------------------------------------------------
    # OUTPUT PATH
    # -------------------------------------------------------

    image_path_norm <- normalizePath(
      image_path,
      winslash = "/",
      mustWork = FALSE
    )


    frame_dir_norm <- normalizePath(
      frame_dir,
      winslash = "/",
      mustWork = FALSE
    )


    if (
      startsWith(
        image_path_norm,
        paste0(
          frame_dir_norm,
          "/"
        )
      )
    ) {

      relative_path <- substring(
        image_path_norm,
        nchar(frame_dir_norm) + 2
      )

    } else {

      relative_path <- basename(
        image_path_norm
      )

    }


    output_path <- file.path(
      animal_dir,
      relative_path
    )


    # Always write JPEG for annotated output

    output_path <- sub(
      "\\.(jpg|jpeg|png)$",
      ".jpg",
      output_path,
      ignore.case = TRUE
    )


    dir.create(
      dirname(output_path),
      recursive = TRUE,
      showWarnings = FALSE
    )


    # -------------------------------------------------------
    # CHECK EXISTING OUTPUT
    # -------------------------------------------------------

    if (
      file.exists(output_path) &&
      !overwrite
    ) {

      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "exists",
        output_path = output_path,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      next
    }


    # -------------------------------------------------------
    # READ IMAGE
    # -------------------------------------------------------

    img <- tryCatch(

      magick::image_read(
        image_path
      ),

      error = function(e) {

        warning(
          "Could not read image: ",
          image_path,
          "\n",
          conditionMessage(e)
        )

        NULL
      }
    )


    if (is.null(img)) {

      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "image_read_error",
        output_path = NA_character_,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      next
    }


    # -------------------------------------------------------
    # IMAGE INFORMATION
    # -------------------------------------------------------

    info <- tryCatch(

      magick::image_info(
        img
      ),

      error = function(e) NULL
    )


    if (
      is.null(info) ||
      nrow(info) == 0
    ) {

      warning(
        "Could not obtain image dimensions: ",
        image_path
      )


      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "image_info_error",
        output_path = NA_character_,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      next
    }


    image_width <- as.numeric(
      info$width[1]
    )


    image_height <- as.numeric(
      info$height[1]
    )


    if (
      is.na(image_width) ||
      is.na(image_height) ||
      image_width <= 0 ||
      image_height <= 0
    ) {

      warning(
        "Invalid image dimensions: ",
        image_path
      )


      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "invalid_dimensions",
        output_path = NA_character_,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      next
    }


    # -------------------------------------------------------
    # CREATE TEMPORARY PNG OVERLAY
    # -------------------------------------------------------

    overlay_file <- tempfile(
      pattern = "monitoR_bbox_",
      fileext = ".png"
    )


    # -------------------------------------------------------
    # DRAW USING BASE R GRAPHICS
    # -------------------------------------------------------

    draw_ok <- tryCatch({

      grDevices::png(
        filename = overlay_file,
        width = image_width,
        height = image_height,
        units = "px",
        bg = "transparent"
      )


      graphics::par(
        mar = c(0, 0, 0, 0),
        xaxs = "i",
        yaxs = "i"
      )


      graphics::plot.new()


      graphics::plot.window(
        xlim = c(
          0,
          image_width
        ),
        ylim = c(
          image_height,
          0
        ),
        asp = 1
      )


      # -----------------------------------------------------
      # DRAW EACH BOUNDING BOX
      # -----------------------------------------------------

      for (j in seq_len(nrow(det))) {

        x <- suppressWarnings(
          as.numeric(
            det$bbox_x[j]
          )
        )

        y <- suppressWarnings(
          as.numeric(
            det$bbox_y[j]
          )
        )

        w <- suppressWarnings(
          as.numeric(
            det$bbox_width[j]
          )
        )

        h <- suppressWarnings(
          as.numeric(
            det$bbox_height[j]
          )
        )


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


        # ---------------------------------------------------
        # VALIDATE NORMALIZED BBOX
        # ---------------------------------------------------

        x <- max(
          0,
          min(
            1,
            x
          )
        )

        y <- max(
          0,
          min(
            1,
            y
          )
        )

        w <- max(
          0,
          min(
            1 - x,
            w
          )
        )

        h <- max(
          0,
          min(
            1 - y,
            h
          )
        )


        if (
          w <= 0 ||
          h <= 0
        ) {

          next

        }


        # ---------------------------------------------------
        # CONVERT NORMALIZED COORDINATES TO PIXELS
        # ---------------------------------------------------

        x1 <- x * image_width

        y1 <- y * image_height

        x2 <- (
          x + w
        ) * image_width

        y2 <- (
          y + h
        ) * image_height


        # ---------------------------------------------------
        # DRAW RECTANGLE
        # ---------------------------------------------------

        graphics::rect(
          xleft   = x1,
          ybottom = y1,
          xright  = x2,
          ytop    = y2,
          border  = "red",
          lwd     = line_width
        )


        # ---------------------------------------------------
        # DRAW LABEL
        # ---------------------------------------------------

        if (label) {

          category <- as.character(
            det$category_label[j]
          )


          conf <- suppressWarnings(
            as.numeric(
              det$confidence[j]
            )
          )


          if (!is.na(conf)) {

            label_text <- paste0(
              category,
              " ",
              sprintf(
                "%.2f",
                conf
              )
            )

          } else {

            label_text <- category

          }


          # -------------------------------------------------
          # LABEL SIZE
          # -------------------------------------------------

          cex_value <- font_size / 12


          text_width <- graphics::strwidth(
            label_text,
            cex = cex_value
          )


          text_height <- graphics::strheight(
            label_text,
            cex = cex_value
          )


          # -------------------------------------------------
          # LABEL POSITION
          # -------------------------------------------------

          label_x <- x1


          label_y <- max(
            text_height,
            y1
          )


          # -------------------------------------------------
          # LABEL BACKGROUND
          # -------------------------------------------------

          graphics::rect(
            xleft   = label_x,
            ybottom = label_y - text_height * 1.4,
            xright  = label_x + text_width * 1.15,
            ytop    = label_y,
            col     = "red",
            border  = NA
          )


          # -------------------------------------------------
          # LABEL TEXT
          # -------------------------------------------------

          graphics::text(
            x = label_x +
              text_width * 0.075,

            y = label_y -
              text_height * 0.65,

            labels = label_text,

            adj = c(
              0,
              0.5
            ),

            col = "white",

            font = 2,

            cex = cex_value
          )

        }

      }


      grDevices::dev.off()

      TRUE


    }, error = function(e) {

      try(
        grDevices::dev.off(),
        silent = TRUE
      )


      warning(
        "Could not create bbox overlay for: ",
        current_id,
        "\n",
        conditionMessage(e)
      )


      FALSE

    })


    # -------------------------------------------------------
    # CHECK OVERLAY
    # -------------------------------------------------------

    if (!draw_ok) {

      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "overlay_error",
        output_path = NA_character_,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      if (
        file.exists(overlay_file)
      ) {

        unlink(
          overlay_file
        )

      }


      next
    }


    # -------------------------------------------------------
    # READ OVERLAY
    # -------------------------------------------------------

    overlay <- tryCatch(

      magick::image_read(
        overlay_file
      ),

      error = function(e) {

        warning(
          "Could not read bbox overlay: ",
          current_id,
          "\n",
          conditionMessage(e)
        )

        NULL
      }
    )


    if (
      file.exists(overlay_file)
    ) {

      unlink(
        overlay_file
      )

    }


    if (is.null(overlay)) {

      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "overlay_read_error",
        output_path = NA_character_,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      next
    }


    # -------------------------------------------------------
    # COMPOSITE OVER ORIGINAL IMAGE
    # -------------------------------------------------------

    annotated <- tryCatch(

      magick::image_composite(
        img,
        overlay,
        operator = "over"
      ),

      error = function(e) {

        warning(
          "Could not composite bbox overlay: ",
          current_id,
          "\n",
          conditionMessage(e)
        )

        NULL
      }
    )


    if (is.null(annotated)) {

      results[[i]] <- data.frame(
        frame_id = current_id,
        status = "composite_error",
        output_path = NA_character_,
        n_boxes = nrow(det),
        stringsAsFactors = FALSE
      )


      next
    }


    # -------------------------------------------------------
    # WRITE IMAGE
    # -------------------------------------------------------

    write_ok <- tryCatch({

      magick::image_write(
        annotated,
        path = output_path,
        format = "jpeg",
        quality = 95
      )

      TRUE

    }, error = function(e) {

      warning(
        "Could not write annotated image: ",
        output_path,
        "\n",
        conditionMessage(e)
      )

      FALSE
    })


    # -------------------------------------------------------
    # RESULT
    # -------------------------------------------------------

    results[[i]] <- data.frame(
      frame_id = current_id,

      status = ifelse(
        write_ok,
        "success",
        "write_error"
      ),

      output_path = ifelse(
        write_ok,
        output_path,
        NA_character_
      ),

      n_boxes = nrow(det),

      stringsAsFactors = FALSE
    )

  }


  # ---------------------------------------------------------
  # 16. COMBINE RESULTS
  # ---------------------------------------------------------

  results <- do.call(
    rbind,
    results
  )


  # ---------------------------------------------------------
  # 17. SAVE RUN LOG
  # ---------------------------------------------------------

  log_file <- file.path(
    metadata_dir,
    "bbox_annotation_run.csv"
  )


  run_info <- data.frame(

    run_datetime = format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S"
    ),

    project = project,

    threshold = threshold,

    overwrite = overwrite,

    label = label,

    line_width = line_width,

    font_size = font_size,

    n_detection_original =
      n_detection_original,

    n_detection_filtered =
      n_detection_filtered,

    n_frames =
      nrow(results),

    n_success =
      sum(
        results$status == "success",
        na.rm = TRUE
      ),

    n_error =
      sum(
        results$status != "success",
        na.rm = TRUE
      ),

    stringsAsFactors = FALSE
  )


  write.csv(
    run_info,
    log_file,
    row.names = FALSE
  )


  # ---------------------------------------------------------
  # 18. SUMMARY
  # ---------------------------------------------------------

  message("")

  message(
    "---------------------------------------------"
  )

  message(
    "Bounding-box annotation completed"
  )

  message(
    "---------------------------------------------"
  )

  message(
    "Detection threshold : ",
    threshold
  )

  message(
    "Detections original : ",
    n_detection_original
  )

  message(
    "Detections retained : ",
    n_detection_filtered
  )

  message(
    "Frames processed    : ",
    nrow(results)
  )

  message(
    "Successful          : ",
    sum(
      results$status == "success",
      na.rm = TRUE
    )
  )

  message(
    "Errors              : ",
    sum(
      results$status != "success",
      na.rm = TRUE
    )
  )

  message(
    "Output directory    : ",
    animal_dir
  )


  invisible(results)
}
