#' Draw MegaDetector bounding boxes on an image
#'
#' @param image_path Character. Input image.
#' @param output_path Character. Output image.
#' @param detections List of MegaDetector detections.
#'
#' @return Invisibly returns output path.
#'
#' @keywords internal
monitoR_draw_bboxes <- function(
    image_path,
    output_path,
    detections
) {

  img <- magick::image_read(
    image_path
  )

  info <- magick::image_info(
    img
  )

  width <- info$width[1]
  height <- info$height[1]

  img <- magick::image_draw(
    img
  )

  for (
    i in seq_along(detections)
  ) {

    det <- detections[[i]]

    bbox <- as.numeric(
      unlist(
        det$bbox
      )
    )

    if (
      length(bbox) != 4
    ) {

      next
    }

    x <- bbox[1] * width
    y <- bbox[2] * height

    w <- bbox[3] * width
    h <- bbox[4] * height

    x2 <- x + w
    y2 <- y + h

    conf <- as.numeric(
      det$conf
    )

    category <- as.character(
      det$category
    )

    label <- switch(
      category,
      "1" = "Animal",
      "2" = "Person",
      "3" = "Vehicle",
      "Unknown"
    )

    label_text <- sprintf(
      "%s %.1f%%",
      label,
      conf * 100
    )

    # ==========================================================
    # RED BOUNDING BOX
    # ==========================================================

    graphics::rect(
      x,
      y,
      x2,
      y2,
      border = "red",
      lwd = 4
    )

    # ==========================================================
    # YELLOW LABEL
    # ==========================================================

    label_y <- max(
      5,
      y - 5
    )

    text_width <- graphics::strwidth(
      label_text,
      cex = 1.2,
      font = 2
    )

    text_height <- graphics::strheight(
      label_text,
      cex = 1.2,
      font = 2
    )

    padding_x <- 8
    padding_y <- 5

    # graphics::rect(
    #   xleft = x,
    #   ybottom = label_y - text_height - padding_y,
    #   xright = x + text_width + (2 * padding_x),
    #   ytop = label_y + padding_y,
    #   col = "yellow",
    #   border = "black",
    #   lwd = 1
    # )

    graphics::text(
      x + padding_x,
      label_y,
      labels = label_text,
      adj = c(0, 1),
      col = "yellow",
      cex = 1.2,
      font = 2
    )
  }

  grDevices::dev.off()

  magick::image_write(
    img,
    path = output_path,
    format = "jpg",
    quality = 95
  )

  invisible(
    output_path
  )
}
