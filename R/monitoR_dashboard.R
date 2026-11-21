# ============================================================
# monitoR_dashboard.R
# ============================================================

#' Launch monitoR species annotation dashboard
#'
#' Interactive Shiny dashboard for reviewing MegaDetector
#' animal detections and assigning species-level information.
#'
#' Species information is retrieved from the internal
#' monitoR species reference table.
#'
#' @param project Character. Path to a monitoR project.
#'
#' @return A Shiny application.
#'
#' @export
#'
#' @importFrom shiny fluidPage fluidRow column mainPanel
#' @importFrom shiny titlePanel h4 h5 hr
#' @importFrom shiny textOutput tableOutput imageOutput
#' @importFrom shiny selectInput sliderInput actionButton
#' @importFrom shiny renderImage renderText renderTable
#' @importFrom shiny observe observeEvent reactiveValues reactive
#' @importFrom shiny showNotification req
#' @importFrom shiny shinyApp
#' @importFrom magick image_read image_modulate image_write
#'
#' @examples
#' \dontrun{
#' monitoR_dashboard(
#'   project = "D:/2_Active_projects/Monitor_test"
#' )
#' }
#'
#' @export

monitoR_dashboard <- function(project) {

  # ==========================================================
  # 1. Check required packages
  # ==========================================================

  required_packages <- c(
    "shiny",
    "magick"
  )

  missing_packages <- required_packages[
    !vapply(
      required_packages,
      requireNamespace,
      quietly = TRUE,
      FUN.VALUE = logical(1)
    )
  ]

  if (length(missing_packages) > 0) {

    stop(
      "The following packages are required:\n",
      paste(
        missing_packages,
        collapse = ", "
      ),
      "\n\nPlease install them first."
    )

  }

  # ==========================================================
  # 2. Check project
  # ==========================================================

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

  # ==========================================================
  # 3. Read monitoR project configuration
  # ==========================================================

  config <- monitoR_config(project)

  # ==========================================================
  # 4. Metadata file
  # ==========================================================

  metadata_file <- file.path(
    project,
    "metadata",
    "frame_metadata_updated.csv"
  )

  if (!file.exists(metadata_file)) {

    stop(
      "frame_metadata_updated.csv was not found:\n",
      metadata_file,
      "\n\nPlease run monitoR_megadetector() first."
    )

  }

  # ==========================================================
  # 5. Read metadata
  # ==========================================================

  meta <- read.csv(
    metadata_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  if (nrow(meta) == 0) {

    stop(
      "frame_metadata_updated.csv contains no records."
    )

  }

  # ==========================================================
  # 6. Helper functions
  # ==========================================================

  # ----------------------------------------------------------
  # Convert different TRUE/FALSE representations to logical
  # ----------------------------------------------------------

  to_logical <- function(x) {

    if (is.logical(x)) {
      return(x)
    }

    x <- tolower(
      trimws(
        as.character(x)
      )
    )

    result <- rep(FALSE, length(x))

    result[
      x %in% c(
        "true",
        "t",
        "1",
        "yes",
        "y"
      )
    ] <- TRUE

    result[
      x %in% c(
        "false",
        "f",
        "0",
        "no",
        "n"
      )
    ] <- FALSE

    result[
      is.na(x) |
        x == ""
    ] <- FALSE

    result

  }


  # ----------------------------------------------------------
  # Safe text extraction
  # ----------------------------------------------------------

  safe_text <- function(
    x,
    default = "-"
  ) {

    if (
      length(x) == 0 ||
      is.null(x)
    ) {

      return(default)

    }

    x <- as.character(
      x[1]
    )

    if (
      is.na(x) ||
      trimws(x) == ""
    ) {

      return(default)

    }

    x

  }


  # ----------------------------------------------------------
  # Get value from a record
  # ----------------------------------------------------------

  get_value <- function(
    x,
    column,
    default = NA_character_
  ) {

    if (
      !column %in% names(x)
    ) {

      return(default)

    }

    value <- x[[column]]

    if (
      length(value) == 0 ||
      is.na(value[1])
    ) {

      return(default)

    }

    as.character(
      value[1]
    )

  }

  # ==========================================================
  # 7. Required metadata columns
  # ==========================================================

  required_columns <- c(
    "frame_id",
    "frame_path",
    "camera_id",
    "datetime",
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

  # ==========================================================
  # 8. Standardize animal detection information
  # ==========================================================

  if (
    !"animal_detected" %in% names(meta)
  ) {

    if (
      "has_animal" %in% names(meta)
    ) {

      meta$animal_detected <-
        to_logical(
          meta$has_animal
        )

    } else if (
      "n_animal" %in% names(meta)
    ) {

      meta$animal_detected <-
        suppressWarnings(
          as.numeric(
            meta$n_animal
          )
        ) > 0

      meta$animal_detected[
        is.na(
          meta$animal_detected
        )
      ] <- FALSE

    } else {

      stop(
        "No animal-detection column was found.\n\n",
        "Expected one of:\n",
        "  animal_detected\n",
        "  has_animal\n",
        "  n_animal"
      )

    }

  } else {

    meta$animal_detected <-
      to_logical(
        meta$animal_detected
      )

  }

  # ----------------------------------------------------------
  # Backward compatibility
  # ----------------------------------------------------------

  if (
    !"has_animal" %in% names(meta)
  ) {

    meta$has_animal <-
      ifelse(
        meta$animal_detected,
        "true",
        "false"
      )

  }

  # ==========================================================
  # 9. Standardize other MegaDetector columns
  # ==========================================================

  if (
    !"human_detected" %in% names(meta)
  ) {

    if (
      "n_human" %in% names(meta)
    ) {

      meta$human_detected <-
        suppressWarnings(
          as.numeric(
            meta$n_human
          )
        ) > 0

    } else {

      meta$human_detected <- FALSE

    }

  } else {

    meta$human_detected <-
      to_logical(
        meta$human_detected
      )

  }


  if (
    !"vehicle_detected" %in% names(meta)
  ) {

    if (
      "n_vehicle" %in% names(meta)
    ) {

      meta$vehicle_detected <-
        suppressWarnings(
          as.numeric(
            meta$n_vehicle
          )
        ) > 0

    } else {

      meta$vehicle_detected <- FALSE

    }

  } else {

    meta$vehicle_detected <-
      to_logical(
        meta$vehicle_detected
      )

  }


  if (
    !"n_animal" %in% names(meta)
  ) {

    meta$n_animal <- 0

  }


  if (
    !"n_human" %in% names(meta)
  ) {

    meta$n_human <- 0

  }


  if (
    !"n_vehicle" %in% names(meta)
  ) {

    meta$n_vehicle <- 0

  }


  if (
    !"max_confidence" %in% names(meta)
  ) {

    meta$max_confidence <- NA_real_

  }

  # ==========================================================
  # 10. Species metadata columns
  # ==========================================================

  if (
    !"species" %in% names(meta)
  ) {

    meta$species <- NA_character_

  }


  if (
    !"scientific_name" %in% names(meta)
  ) {

    meta$scientific_name <- NA_character_

  }

  # ==========================================================
  # 11. Conservation status columns
  # ==========================================================

  if (
    !"IUCN_2025" %in% names(meta)
  ) {

    meta[["IUCN_2025"]] <-
      NA_character_

  }


  if (
    !"CITES_2025" %in% names(meta)
  ) {

    meta[["CITES_2025"]] <-
      NA_character_

  }


  if (
    !"P106_2018" %in% names(meta)
  ) {

    meta[["P106_2018"]] <-
      NA_character_

  }

  # ==========================================================
  # 12. Read internal species reference
  # ==========================================================

  species_table <-
    monitoR_species()

  if (
    !is.data.frame(
      species_table
    )
  ) {

    stop(
      "monitoR_species() did not return a data.frame."
    )

  }

  # ----------------------------------------------------------
  # Required species columns
  # ----------------------------------------------------------

  required_species_columns <- c(
    "common_name",
    "scientific_name",
    "IUCN_2025",
    "CITES_2025",
    "P106_2018"
  )

  missing_species_columns <-
    setdiff(
      required_species_columns,
      names(species_table)
    )

  if (
    length(
      missing_species_columns
    ) > 0
  ) {

    stop(
      "The internal species table is missing:\n",
      paste(
        missing_species_columns,
        collapse = ", "
      ),
      "\n\nExpected columns:\n",
      paste(
        required_species_columns,
        collapse = ", "
      )
    )

  }

  # ----------------------------------------------------------
  # Standardize species table
  # ----------------------------------------------------------

  species_table$common_name <-
    as.character(
      species_table$common_name
    )

  species_table$scientific_name <-
    as.character(
      species_table$scientific_name
    )

  species_table$IUCN_2025 <-
    as.character(
      species_table$IUCN_2025
    )

  species_table$CITES_2025 <-
    as.character(
      species_table$CITES_2025
    )

  species_table[["P106_2018"]] <-
    as.character(
      species_table[["P106_2018"]]
    )

  # ==========================================================
  # 13. Identify animal frames that still need identification
  # ==========================================================

  species_empty <- is.na(meta$species) |
    trimws(as.character(meta$species)) == "" |
    trimws(as.character(meta$species)) == "NA"

  animal_idx <- which(
    meta$animal_detected &
      species_empty
  )

  if (
    length(animal_idx) == 0
  ) {

    stop(
      "No animal detections still require species identification."
    )

  }

  # ==========================================================
  # 14. USER INTERFACE
  # ==========================================================

  ui <- shiny::fluidPage(

    # --------------------------------------------------------
    # CSS
    # --------------------------------------------------------

    shiny::tags$head(

      shiny::tags$style(
        shiny::HTML("

        body {
          font-family: Arial, sans-serif;
        }

        .image-panel {
          padding: 5px;
        }

        /* Keep image within the left panel */
        .image-panel img {
          max-width: 100% !important;
          width: auto !important;
          height: auto !important;
          object-fit: contain;
        }

        .control-panel {
          background-color: #f7f7f7;
          padding: 15px;
          border-radius: 6px;
        }

        .status-box {
          background-color: white;
          border: 1px solid #dddddd;
          border-radius: 5px;
          padding: 8px;
        }

        .section-title {
          font-weight: bold;
          margin-top: 8px;
          margin-bottom: 8px;
        }

        .btn {
          margin-right: 5px;
        }

      ")
      )

    ),


    # --------------------------------------------------------
    # TITLE
    # --------------------------------------------------------

    shiny::titlePanel(
      "monitoR — Camera Trap Species Annotation"
    ),


    # --------------------------------------------------------
    # MAIN LAYOUT
    # --------------------------------------------------------

    shiny::fluidRow(

      # ======================================================
      # LEFT: IMAGE + RECORD INFORMATION
      # ======================================================

      shiny::column(

        width = 8,

        class = "image-panel",

        shiny::h4(
          textOutput("record_title")
        ),

        shiny::imageOutput(
          outputId = "animal_image",
          height = "auto"
        ),

        shiny::h4(
          "Record Information"
        ),

        shiny::tableOutput(
          outputId = "record_info"
        )

      ),


      # ======================================================
      # RIGHT: CONTROL PANEL
      # ======================================================

      shiny::column(

        width = 4,

        class = "control-panel",

        # ----------------------------------------------------
        # SPECIES
        # ----------------------------------------------------

        shiny::h4(
          "Species Identification"
        ),

        shiny::selectInput(

          inputId = "species",

          label = "Species:",

          choices = c(
            "",
            species_table$common_name
          ),

          selected = ""

        ),


        # ----------------------------------------------------
        # IMAGE ADJUSTMENT
        # ----------------------------------------------------

        shiny::h4(
          "Image Adjustment"
        ),

        shiny::sliderInput(
          inputId = "brightness",
          label = "Brightness:",
          min = 0.5,
          max = 2,
          value = 1,
          step = 0.05
        ),

        # ----------------------------------------------------
        # MEGADETECTOR
        # ----------------------------------------------------

        shiny::h4(
          "MegaDetector"
        ),

        shiny::div(

          class = "status-box",

          shiny::textOutput(
            outputId = "megadetector_info"
          )

        ),


        # ----------------------------------------------------
        # CONSERVATION STATUS
        # ----------------------------------------------------

        shiny::h4(
          "Conservation Status"
        ),

        shiny::div(

          class = "status-box",

          shiny::textOutput(
            outputId = "conservation_info"
          )

        ),


        # ----------------------------------------------------
        # NAVIGATION
        # ----------------------------------------------------

        shiny::actionButton(
          inputId = "previous",
          label = "Previous"
        ),

        shiny::actionButton(
          inputId = "save_next",
          label = "Save & Next"
        ),

        shiny::br(),
        shiny::br(),

        shiny::textOutput(
          outputId = "progress"
        )

      )

    )

  )


  # ==========================================================
  # 15. SERVER
  # ==========================================================

  server <- function(
    input,
    output,
    session
  ) {

    # ========================================================
    # Reactive values
    # ========================================================

    rv <- shiny::reactiveValues(

      meta = meta,

      animal_idx = animal_idx,

      current_position = 1

    )

    # ========================================================
    # Current record
    # ========================================================

    current_record <- shiny::reactive({

      shiny::req(
        length(
          rv$animal_idx
        ) > 0
      )

      idx <-
        rv$animal_idx[
          rv$current_position
        ]

      rv$meta[
        idx,
        ,
        drop = FALSE
      ]

    })

    # ========================================================
    # Record title
    # ========================================================

    output$record_title <-
      shiny::renderText({

        paste0(
          "Animal Record ",
          rv$current_position,
          " / ",
          length(
            rv$animal_idx
          )
        )

      })

    # ========================================================
    # Progress
    # ========================================================

    output$progress <-
      shiny::renderText({

        paste0(
          "Progress: ",
          rv$current_position,
          " / ",
          length(
            rv$animal_idx
          ),
          " animal frames"
        )

      })

    # ========================================================
    # Animal image
    # ========================================================

    output$animal_image <-
      shiny::renderImage({

        rec <- current_record()

        camera_id <-
          safe_text(
            rec$camera_id[1]
          )

        frame_path <-
          safe_text(
            rec$frame_path[1]
          )

        frame_file <-
          basename(
            frame_path
          )

        # ----------------------------------------------------
        # First look in 03_ANIMAL
        # ----------------------------------------------------

        image_file <-
          file.path(
            config$animal_output,
            camera_id,
            frame_file
          )

        # ----------------------------------------------------
        # Fallback to original frame path
        # ----------------------------------------------------

        if (
          !file.exists(
            image_file
          )
        ) {

          image_file <-
            frame_path

        }

        # ----------------------------------------------------
        # Image does not exist
        # ----------------------------------------------------

        if (
          !file.exists(
            image_file
          )
        ) {

          return(
            list(
              src = "",
              alt = "Image not found"
            )
          )

        }

        # ----------------------------------------------------
        # Brightness
        # ----------------------------------------------------

        brightness <-
          input$brightness

        if (
          is.null(
            brightness
          ) ||
          is.na(
            brightness
          )
        ) {

          brightness <- 1

        }

        # ----------------------------------------------------
        # Temporary image
        # ----------------------------------------------------

        temp_file <-
          tempfile(
            fileext = ".jpg"
          )

        # ----------------------------------------------------
        # Read image
        # ----------------------------------------------------

        img <-
          magick::image_read(
            image_file
          )

        # ----------------------------------------------------
        # Adjust brightness
        # ----------------------------------------------------

        img <-
          magick::image_modulate(
            img,
            brightness =
              brightness * 100
          )

        # ----------------------------------------------------
        # Write temporary image
        # ----------------------------------------------------

        magick::image_write(
          img,
          path = temp_file,
          format = "jpeg"
        )

        # ----------------------------------------------------
        # Return image
        #
        # height controls image size while preserving
        # the original aspect ratio.
        # ----------------------------------------------------

        list(
          src = temp_file,
          contentType = "image/jpeg",
          alt = frame_file
        )

      },
      deleteFile = TRUE
      )

    # ========================================================
    # MegaDetector information
    # ========================================================

    output$megadetector_info <-
      shiny::renderText({

        rec <-
          current_record()

        animal <-
          safe_text(
            rec$animal_detected[1]
          )

        n_animal <-
          safe_text(
            rec$n_animal[1]
          )

        human <-
          safe_text(
            rec$human_detected[1]
          )

        vehicle <-
          safe_text(
            rec$vehicle_detected[1]
          )

        confidence <-
          rec$max_confidence[1]

        # ----------------------------------------------------
        # Confidence
        # ----------------------------------------------------

        if (
          is.na(
            confidence
          ) ||
          confidence == ""
        ) {

          confidence_text <- "-"

        } else {

          confidence_text <-
            sprintf(
              "%.3f",
              as.numeric(
                confidence
              )
            )

        }

        paste0(

          "Animal detected: ",
          animal,

          " | Animals: ",
          n_animal,

          " | Human: ",
          human,

          " | Vehicle: ",
          vehicle,

          " | Max confidence: ",
          confidence_text

        )

      })

    # ========================================================
    # Conservation status
    # ========================================================

    output$conservation_info <-
      shiny::renderText({

        rec <-
          current_record()

        scientific_name <-
          safe_text(
            rec$scientific_name[1]
          )

        iucn <-
          safe_text(
            rec[["IUCN_2025"]][1]
          )

        cites <-
          safe_text(
            rec[["CITES_2025"]][1]
          )

        p106 <-
          safe_text(
            rec[["P106_2018"]][1]
          )

        paste0(

          "Scientific name: ",
          scientific_name,

          "\n",

          "IUCN 2025: ",
          iucn,

          "\n",

          "CITES 2025: ",
          cites,

          "\n",

          "P106/2018: ",
          p106

        )

      })

    # ========================================================
    # Record information
    # ========================================================

    output$record_info <-
      shiny::renderTable({

        rec <-
          current_record()

        data.frame(

          Field = c(

            "Camera ID",

            "Date & Time",

            "Frame ID",

            "Frame Path",

            "Source Video",

            "Frame Number",

            "Frame Time (sec)",

            "Animal Detected",

            "Number of Animals",

            "Species",

            "Scientific Name",

            "IUCN 2025",

            "CITES 2025",

            "P106/2018"

          ),

          Value = c(

            safe_text(
              rec$camera_id[1]
            ),

            safe_text(
              rec$datetime[1]
            ),

            safe_text(
              rec$frame_id[1]
            ),

            safe_text(
              rec$frame_path[1]
            ),

            safe_text(
              rec$source_file[1]
            ),

            safe_text(
              get_value(
                rec,
                "frame_number"
              )
            ),

            safe_text(
              get_value(
                rec,
                "frame_time_sec"
              )
            ),

            safe_text(
              rec$animal_detected[1]
            ),

            safe_text(
              rec$n_animal[1]
            ),

            safe_text(
              rec$species[1]
            ),

            safe_text(
              rec$scientific_name[1]
            ),

            safe_text(
              rec[["IUCN_2025"]][1]
            ),

            safe_text(
              rec[["CITES_2025"]][1]
            ),

            safe_text(
              rec[["P106_2018"]][1]
            )

          ),

          stringsAsFactors = FALSE

        )

      })

    # ========================================================
    # Update species selector
    # ========================================================

    shiny::observe({

      rec <-
        current_record()

      selected_species <-
        safe_text(
          rec$species[1],
          default = ""
        )

      shiny::updateSelectInput(

        session,

        inputId = "species",

        selected =
          selected_species

      )

    })

    # ========================================================
    # Current video information
    # ========================================================

    output$current_video_info <-
      shiny::renderText({

        rec <-
          current_record()

        source_file <-
          as.character(
            rec$source_file[1]
          )

        same_video <-
          which(

            as.character(
              rv$meta$source_file
            ) == source_file &

              rv$meta$animal_detected

          )

        if (
          length(
            same_video
          ) == 0
        ) {

          return(
            "No other animal detections found in this video."
          )

        }

        video_species <-
          unique(
            rv$meta$species[
              same_video
            ]
          )

        video_species <-
          video_species[
            !is.na(
              video_species
            ) &
              trimws(
                video_species
              ) != ""
          ]

        species_text <-
          if (
            length(
              video_species
            ) == 0
          ) {

            "Not yet identified"

          } else {

            paste(
              video_species,
              collapse = ", "
            )

          }

        paste0(

          "Animal frames in this video: ",
          length(
            same_video
          ),

          "\n",

          "Species assigned: ",
          species_text

        )

      })

    # ========================================================
    # SAVE & NEXT
    # ========================================================

    shiny::observeEvent(

      input$save_next,

      {

        # ----------------------------------------------------
        # Selected species
        # ----------------------------------------------------

        selected_species <-
          input$species

        # ----------------------------------------------------
        # Validate
        # ----------------------------------------------------

        if (
          is.null(
            selected_species
          ) ||
          selected_species == ""
        ) {

          shiny::showNotification(

            "Please select a species first.",

            type = "error"

          )

          return()

        }

        # ----------------------------------------------------
        # Match species
        # ----------------------------------------------------

        species_match <-
          match(
            selected_species,
            species_table$common_name
          )

        if (
          is.na(
            species_match
          )
        ) {

          shiny::showNotification(

            "Selected species was not found in species.csv.",

            type = "error"

          )

          return()

        }

        # ----------------------------------------------------
        # Extract species information
        # ----------------------------------------------------

        selected_scientific <-
          species_table$scientific_name[
            species_match
          ]

        selected_iucn <-
          species_table$IUCN_2025[
            species_match
          ]

        selected_cites <-
          species_table$CITES_2025[
            species_match
          ]

        selected_p106 <-
          species_table[["P106_2018"]][
            species_match
          ]

        # ----------------------------------------------------
        # Current frame
        # ----------------------------------------------------

        current_idx <-
          rv$animal_idx[
            rv$current_position
          ]

        source_file <-
          as.character(
            rv$meta$source_file[
              current_idx
            ]
          )

        # ----------------------------------------------------
        # Find all animal frames from same video
        # ----------------------------------------------------

        same_video_idx <-
          which(

            as.character(
              rv$meta$source_file
            ) == source_file &

              rv$meta$animal_detected

          )

        # ----------------------------------------------------
        # Assign species
        # ----------------------------------------------------

        rv$meta$species[
          same_video_idx
        ] <-
          selected_species

        # ----------------------------------------------------
        # Scientific name
        # ----------------------------------------------------

        rv$meta$scientific_name[
          same_video_idx
        ] <-
          selected_scientific

        # ----------------------------------------------------
        # IUCN
        # ----------------------------------------------------

        rv$meta[["IUCN_2025"]][
          same_video_idx
        ] <-
          selected_iucn

        # ----------------------------------------------------
        # CITES
        # ----------------------------------------------------

        rv$meta[["CITES_2025"]][
          same_video_idx
        ] <-
          selected_cites

        # ----------------------------------------------------
        # P106
        # ----------------------------------------------------

        rv$meta[["P106_2018"]][
          same_video_idx
        ] <-
          selected_p106

        # ====================================================
        # Save metadata
        # ====================================================

        write.csv(

          rv$meta,

          metadata_file,

          row.names = FALSE,

          na = ""

        )

        # ====================================================
        # Notification
        # ====================================================

        shiny::showNotification(

          paste0(

            "Saved: ",
            selected_species,

            " | ",
            selected_scientific,

            "\n",

            "IUCN 2025: ",
            safe_text(
              selected_iucn
            ),

            " | ",

            "CITES 2025: ",
            safe_text(
              selected_cites
            ),

            " | ",

            "P106_2018: ",
            safe_text(
              selected_p106
            )

          ),

          type = "message",

          duration = 5

        )

        # ====================================================
        # Move to next
        # ====================================================

        if (
          rv$current_position <
          length(
            rv$animal_idx
          )
        ) {

          rv$current_position <-
            rv$current_position + 1

        } else {

          shiny::showNotification(

            "All animal records have been reviewed.",

            type = "message",

            duration = 5

          )

        }

      }

    )

    # ========================================================
    # PREVIOUS
    # ========================================================

    shiny::observeEvent(

      input$previous,

      {

        if (
          rv$current_position > 1
        ) {

          rv$current_position <-
            rv$current_position - 1

        } else {

          shiny::showNotification(

            "This is the first animal record.",

            type = "warning"

          )

        }

      }

    )

  }

  # ==========================================================
  # 16. Launch application
  # ==========================================================

  shiny::shinyApp(

    ui = ui,

    server = server

  )

}
