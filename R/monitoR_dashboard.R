#' Launch the monitoR species identification dashboard
#'
#' Launches a Shiny application for manual species identification
#' of camera-trap images containing animal detections.
#'
#' The dashboard retains all records in the master metadata table,
#' while displaying only records with animal detections.
#'
#' When one animal frame from a video is identified, the same species
#' is assigned to all animal frames originating from that source video.
#'
#' @param project Path to a monitoR project directory.
#'
#' @return A Shiny application object.
#'
#' @export
monitoR_dashboard <- function(project) {

  # ------------------------------------------------------------
  # 1. Validate project
  # ------------------------------------------------------------

  if (
    missing(project) ||
    length(project) != 1 ||
    is.na(project) ||
    !nzchar(project)
  ) {
    stop(
      "`project` must be a valid project directory."
    )
  }

  project <- normalizePath(
    project,
    winslash = "/",
    mustWork = FALSE
  )

  if (!dir.exists(project)) {
    stop(
      "Project directory does not exist:\n",
      project
    )
  }


  # ------------------------------------------------------------
  # 2. Read project configuration
  # ------------------------------------------------------------

  config <- monitoR_config(project)

  metadata_file <- file.path(
    config$metadata_path,
    "frame_metadata_updated.csv"
  )

  if (!file.exists(metadata_file)) {
    stop(
      "File `frame_metadata_updated.csv` was not found:\n",
      metadata_file,
      "\n\nPlease run monitoR_megadetector() first."
    )
  }


  # ------------------------------------------------------------
  # 3. Read species reference
  # ------------------------------------------------------------

  species_table <- monitoR_species()

  if (
    !all(
      c(
        "common_name",
        "scientific_name"
      ) %in% names(species_table)
    )
  ) {
    stop(
      "Species reference table must contain ",
      "`common_name` and `scientific_name` columns."
    )
  }


  # ------------------------------------------------------------
  # 4. Read metadata
  # ------------------------------------------------------------

  meta <- read.csv(
    metadata_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )


  # ------------------------------------------------------------
  # 5. Check required columns
  # ------------------------------------------------------------

  required_columns <- c(
    "frame_id",
    "frame_path",
    "camera_id",
    "datetime",
    "has_animal",
    "source_file"
  )

  missing_columns <- setdiff(
    required_columns,
    names(meta)
  )

  if (length(missing_columns) > 0) {
    stop(
      "The following required columns are missing:\n",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  }


  # ------------------------------------------------------------
  # 6. Create species columns if necessary
  # ------------------------------------------------------------

  if (!"species" %in% names(meta)) {
    meta$species <- ""
  }

  if (!"scientific_name" %in% names(meta)) {
    meta$scientific_name <- ""
  }


  # ------------------------------------------------------------
  # 7. Identify animal records
  # ------------------------------------------------------------

  has_animal <- tolower(
    trimws(
      as.character(
        meta$has_animal
      )
    )
  )

  animal_idx <- which(
    !is.na(has_animal) &
      has_animal == "true"
  )

  if (length(animal_idx) == 0) {
    stop(
      "No frames with animal detections were found."
    )
  }


  # ------------------------------------------------------------
  # 8. User interface
  # ------------------------------------------------------------

  ui <- shiny::fluidPage(

    shiny::titlePanel(
      "monitoR - Species Identification"
    ),

    shiny::fluidRow(

      # Image panel
      shiny::column(
        width = 9,

        shiny::wellPanel(

          shiny::imageOutput(
            "photo",
            height = "800px"
          )

        )
      ),

      # Information panel
      shiny::column(
        width = 3,

        shiny::wellPanel(

          shiny::h4(
            "Record Information"
          ),

          shiny::verbatimTextOutput(
            "info"
          ),

          shiny::hr(),

          shiny::h4(
            "Species Identification"
          ),

          shiny::selectInput(
            inputId = "species",
            label = "Species",
            choices = c(
              "Select species..." = "",
              species_table$common_name
            ),
            selected = "",
            width = "100%"
          ),

          shiny::br(),

          # Select brightness
          shiny::sliderInput(
            inputId = "brightness",
            label = "Brightness",
            min = 50,
            max = 200,
            value = 100,
            step = 5,
            width = "100%"
          ),

          shiny::fluidRow(

            shiny::column(
              width = 6,

              shiny::actionButton(
                inputId = "previous",
                label = "Previous",
                width = "100%"
              )
            ),

            shiny::column(
              width = 6,

              shiny::actionButton(
                inputId = "save_next",
                label = "Save & Next",
                class = "btn-primary",
                width = "100%"
              )
            )

          ),

          shiny::hr(),

          shiny::h4(
            "Progress"
          ),

          shiny::textOutput(
            "progress"
          ),

          shiny::hr(),

          shiny::h4(
            "Current Video"
          ),

          shiny::textOutput(
            "video_info"
          )

        )
      )

    )
  )


  # ============================================================
  # SERVER
  # ============================================================

  server <- function(input, output, session) {

    # ----------------------------------------------------------
    # Reactive values
    # ----------------------------------------------------------

    rv <- shiny::reactiveValues()

    # Keep COMPLETE metadata
    rv$meta <- meta

    # Index of animal records only
    rv$animal_idx <- animal_idx


    # ----------------------------------------------------------
    # Start at first unidentified animal
    # ----------------------------------------------------------

    unidentified <- animal_idx[
      is.na(
        meta$species[
          animal_idx
        ]
      ) |
        trimws(
          as.character(
            meta$species[
              animal_idx
            ]
          )
        ) == ""
    ]

    if (length(unidentified) > 0) {

      rv$animal_position <- match(
        unidentified[1],
        animal_idx
      )

    } else {

      rv$animal_position <- 1

    }


    # ----------------------------------------------------------
    # Current row
    # ----------------------------------------------------------

    current_row <- shiny::reactive({

      rv$animal_idx[
        rv$animal_position
      ]

    })


    # ----------------------------------------------------------
    # Display image
    # ----------------------------------------------------------

    output$photo <- shiny::renderImage({

      row <- current_row()

      shiny::req(row)

      camera_id <- as.character(
        rv$meta$camera_id[row]
      )

      frame_path <- as.character(
        rv$meta$frame_path[row]
      )

      image_file <- file.path(
        config$animal_output,
        camera_id,
        basename(frame_path)
      )

      if (
        is.na(image_file) ||
        !nzchar(image_file) ||
        !file.exists(image_file)
      ) {

        return(
          list(
            src = "",
            contentType = "image/jpeg"
          )
        )

      }

      # ----------------------------------------------------------
      # Read image
      # ----------------------------------------------------------

      img <- magick::image_read(
        image_file
      )

      # ----------------------------------------------------------
      # Apply brightness adjustment
      # ----------------------------------------------------------

      brightness <- input$brightness

      if (
        is.null(brightness) ||
        is.na(brightness)
      ) {

        brightness <- 100

      }

      if (
        brightness != 100
      ) {

        img <- magick::image_modulate(
          img,
          brightness = brightness,
          saturation = 100,
          hue = 100
        )

      }

      # ----------------------------------------------------------
      # Create temporary image
      # ----------------------------------------------------------

      temp_file <- tempfile(
        fileext = ".jpg"
      )

      magick::image_write(
        img,
        path = temp_file,
        format = "jpg",
        quality = 95
      )

      list(
        src = temp_file,
        contentType = "image/jpeg"
      )

    }, deleteFile = TRUE)


    # ----------------------------------------------------------
    # Record information
    # ----------------------------------------------------------

    output$info <- shiny::renderPrint({

      row <- current_row()

      shiny::req(row)

      x <- rv$meta[
        row,
        ,
        drop = FALSE
      ]

      get_value <- function(
    data,
    column
      ) {

        if (column %in% names(data)) {

          value <- data[[column]][1]

          if (is.na(value)) {
            return("NA")
          }

          return(
            as.character(value)
          )

        }

        return("NA")

      }

      cat(
        "Camera       : ",
        get_value(x, "camera_id"),

        "\n\n",

        "Date / Time  : ",
        get_value(x, "datetime"),

        "\n\n",

        "Frame ID     : ",
        get_value(x, "frame_id"),

        "\n\n",

        "Frame        : ",
        basename(
          get_value(x, "frame_path")
        ),

        "\n\n",

        "Source video : ",
        basename(
          get_value(x, "source_file")
        ),

        "\n\n",

        "Frame number : ",
        get_value(x, "frame_number"),

        "\n\n",

        "Frame time   : ",
        get_value(x, "frame_time_sec"),

        " sec",

        "\n\n",

        "Detections   : ",
        get_value(x, "n_detections"),

        "\n\n",

        "Animal       : ",
        get_value(x, "has_animal"),

        "\n\n",

        "Species      : ",
        get_value(x, "species"),

        "\n\n",

        "Record       : ",
        row,
        " / ",
        nrow(rv$meta),

        "\n\n",

        "Animal record: ",
        rv$animal_position,
        " / ",
        length(rv$animal_idx)
      )

    })


    # ----------------------------------------------------------
    # Current video information
    # ----------------------------------------------------------

    output$video_info <- shiny::renderText({

      row <- current_row()

      shiny::req(row)

      source_file <- as.character(
        rv$meta$source_file[row]
      )

      same_video <- which(
        as.character(
          rv$meta$source_file
        ) == source_file &
          tolower(
            trimws(
              as.character(
                rv$meta$has_animal
              )
            )
          ) == "true"
      )

      n_frames <- length(
        same_video
      )

      assigned_species <- unique(
        trimws(
          as.character(
            rv$meta$species[
              same_video
            ]
          )
        )
      )

      assigned_species <- assigned_species[
        !is.na(assigned_species) &
          assigned_species != ""
      ]

      if (
        length(assigned_species) == 0
      ) {

        species_text <- "Not yet identified"

      } else {

        species_text <- paste(
          assigned_species,
          collapse = ", "
        )

      }

      paste0(
        "Animal frames in this video: ",
        n_frames,
        "\n",
        "Species assigned: ",
        species_text
      )

    })


    # ----------------------------------------------------------
    # Progress
    # ----------------------------------------------------------

    output$progress <- shiny::renderText({

      total_animal <- length(
        rv$animal_idx
      )

      identified <- sum(
        !is.na(
          rv$meta$species[
            rv$animal_idx
          ]
        ) &
          trimws(
            as.character(
              rv$meta$species[
                rv$animal_idx
              ]
            )
          ) != ""
      )

      percentage <- if (
        total_animal > 0
      ) {

        round(
          identified /
            total_animal *
            100,
          1
        )

      } else {

        0

      }

      paste0(
        "Animal records identified: ",
        identified,
        " / ",
        total_animal,
        " (",
        percentage,
        "%)"
      )

    })


    # ----------------------------------------------------------
    # Update species selector
    # ----------------------------------------------------------

    shiny::observe({

      row <- current_row()

      shiny::req(row)

      current_species <-
        rv$meta$species[row]

      if (
        is.na(current_species) ||
        trimws(
          as.character(
            current_species
          )
        ) == ""
      ) {

        shiny::updateSelectInput(
          session,
          "species",
          selected = ""
        )

      } else {

        shiny::updateSelectInput(
          session,
          "species",
          selected = current_species
        )

      }

    })


    # ==========================================================
    # SAVE & NEXT
    # ==========================================================

    shiny::observeEvent(

      input$save_next,

      {

        row <- current_row()

        shiny::req(row)

        selected_species <-
          input$species


        # ------------------------------------------------------
        # Validate selection
        # ------------------------------------------------------

        if (
          is.null(selected_species) ||
          is.na(selected_species) ||
          selected_species == ""
        ) {

          shiny::showNotification(
            "Please select a species before saving.",
            type = "warning",
            duration = 3
          )

          return()

        }


        # ------------------------------------------------------
        # Find scientific name
        # ------------------------------------------------------

        species_match <- match(
          selected_species,
          species_table$common_name
        )

        if (is.na(species_match)) {

          shiny::showNotification(
            "Species was not found in the reference table.",
            type = "error",
            duration = 4
          )

          return()

        }

        selected_scientific <-
          species_table$scientific_name[
            species_match
          ]


        # ======================================================
        # IDENTIFY SOURCE VIDEO
        # ======================================================

        source_file <- as.character(
          rv$meta$source_file[row]
        )


        # ------------------------------------------------------
        # Find animal frames from same video
        # ------------------------------------------------------

        same_video_idx <- which(

          as.character(
            rv$meta$source_file
          ) == source_file &

            tolower(
              trimws(
                as.character(
                  rv$meta$has_animal
                )
              )
            ) == "true"

        )


        # ------------------------------------------------------
        # Apply species to all animal frames
        # from the same video
        # ------------------------------------------------------

        rv$meta$species[
          same_video_idx
        ] <- selected_species

        rv$meta$scientific_name[
          same_video_idx
        ] <- selected_scientific


        # ------------------------------------------------------
        # Save COMPLETE metadata
        # ------------------------------------------------------

        write.csv(
          rv$meta,
          metadata_file,
          row.names = FALSE
        )


        # ------------------------------------------------------
        # Notification
        # ------------------------------------------------------

        shiny::showNotification(

          paste0(
            selected_species,
            " assigned to ",
            length(same_video_idx),
            " animal frame(s) from this video."
          ),

          type = "message",

          duration = 4

        )


        # ======================================================
        # FIND NEXT UNIDENTIFIED ANIMAL
        # ======================================================

        remaining_unidentified <- rv$animal_idx[

          is.na(
            rv$meta$species[
              rv$animal_idx
            ]
          ) |

            trimws(
              as.character(
                rv$meta$species[
                  rv$animal_idx
                ]
              )
            ) == ""

        ]


        # ------------------------------------------------------
        # Move to next record
        # ------------------------------------------------------

        if (
          length(
            remaining_unidentified
          ) > 0
        ) {

          later_records <-
            remaining_unidentified[
              remaining_unidentified > row
            ]

          if (
            length(later_records) > 0
          ) {

            next_row <- later_records[1]

          } else {

            next_row <- remaining_unidentified[1]

          }

          rv$animal_position <-
            match(
              next_row,
              rv$animal_idx
            )

        } else {

          shiny::showNotification(

            "All animal records have been identified.",

            type = "message",

            duration = 5

          )

        }

      }

    )


    # ==========================================================
    # PREVIOUS
    # ==========================================================

    shiny::observeEvent(

      input$previous,

      {

        if (
          rv$animal_position > 1
        ) {

          rv$animal_position <-
            rv$animal_position - 1

        }

      }

    )

  }


  # ============================================================
  # LAUNCH APPLICATION
  # ============================================================

  shiny::shinyApp(
    ui = ui,
    server = server
  )

}
