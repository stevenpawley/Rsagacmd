#' Execute a SAGA-GIS tool through the command line interface
#'
#' Runs a single SAGA-GIS tool via the `saga_cmd` executable. This is the
#' workhorse called by every dynamically generated tool function in a `saga`
#' object (e.g. `saga$ta_morphometry$slope_aspect_curvature()`), and is
#' exported so that advanced users can call a tool directly by library and
#' tool name.
#'
#' @param lib A character specifying the name of the SAGA-GIS library to
#'   execute, e.g. `"ta_morphometry"`.
#' @param tool A character specifying the name of the SAGA-GIS tool to
#'   execute, e.g. `"slope_aspect_curvature"`.
#' @param senv A saga environment object, as created by [saga_gis()].
#' @param .intern A logical specifying whether to load the outputs from the
#'   SAGA-GIS geoprocessing operation as an R object. Overrides the `intern`
#'   setting of the `saga` object.
#' @param .all_outputs A logical to specify whether to automatically output all
#'   results from the selected SAGA tool and load them as R objects
#'   (default = TRUE). If `.all_outputs = FALSE` then the file paths to store
#'   the tool's results will have to be manually specified in the arguments.
#'   Overrides the `all_outputs` setting of the `saga` object.
#' @param .verbose Option to output all messages during the execution of
#'   `saga_cmd`. Overrides the saga environment setting.
#' @param ... Named arguments and values for the SAGA-GIS tool, using the
#'   lowercase argument names of the generated tool functions, e.g.
#'   `dem = my_dem, radius = 3`.
#'
#' @return The output of the SAGA-GIS tool loaded as an R object (a
#'   `SpatRaster`, `sf`/`SpatVector`, tibble, or a named list of these when
#'   the tool returns multiple outputs). If `.intern = FALSE`, the file
#'   paths of the outputs are returned instead.
#'
#' @seealso [saga_gis()] to create the `saga` object whose tool functions call
#'   this function internally.
#'
#' @export
#' @examples
#' \dontrun{
#' library(Rsagacmd)
#'
#' saga <- saga_gis()
#' senv <- environment(saga[[1]][[1]])$senv
#'
#' # call a tool directly by library and tool name
#' saga_execute(
#'   lib = "ta_morphometry",
#'   tool = "slope_aspect_curvature",
#'   senv = senv,
#'   dem = read_srtm()
#' )
#' }
saga_execute <-
  function(lib,
           tool,
           senv,
           .intern = NULL,
           .all_outputs = NULL,
           .verbose = NULL,
           ...) {
    args <- c(...)

    # get tool and saga settings
    tools_in_library <- senv$libraries[[lib]]
    selected_tool <- tools_in_library[[tool]]
    params <- selected_tool$params
    tool_cmd <- selected_tool$tool_id
    saga_cmd <- senv$saga_cmd
    saga_config <- senv$saga_config
    temp_path <- senv$temp_path
    raster_backend <- senv$raster_backend
    vector_backend <- senv$vector_backend
    verbose <- senv$verbose
    intern <- senv$intern
    all_outputs <- senv$all_outputs
    raster_format <- senv$raster_format
    vector_format <- senv$vector_format

    # override saga object options with those supplied from tool
    if (!is.null(.verbose)) {
      verbose <- .verbose
    }

    if (!is.null(.intern)) {
      intern <- .intern
    }

    if (!is.null(.all_outputs)) {
      all_outputs <- .all_outputs
    }

    # update parameters object with argument values
    for (arg_name in names(args)) {
      if (arg_name %in% names(params)) {
        # fail fast with a clear error if the value violates the parameter's
        # parsed constraints (range, choices, type) before running saga_cmd
        validate_parameter(params[[arg_name]], arg_name, args[[arg_name]])
        params[[arg_name]]$value <- args[[arg_name]]
      } else if (!startsWith(arg_name, ".")) {
        # warn about unrecognized arguments (e.g. typos) instead of silently
        # dropping them; dot-prefixed arguments are internal controls
        rlang::warn(
          paste0(
            "Argument ",
            crayon_style(paste0("'", arg_name, "'"), "bold", "yellow"),
            " is not a parameter of the SAGA-GIS tool (library = ",
            lib, ", tool = ", tool, ") and will be ignored"
          )
        )
      }
    }

    # save in-memory R objects to files for saga_cmd to access
    params <-
      update_parameters_file(params, temp_path, raster_format, vector_format)

    # optionally use tempfiles for unspecified outputs
    if (all_outputs == TRUE) {
      params <- update_parameters_tempfiles(
        params, temp_path, raster_format,
        vector_format
      )
    }

    # remove unused parameter objects
    params <- drop_parameters(params)

    if (length(params) == 0) {
      rlang::abort("No outputs have been specified")
    }

    # check if any outputs will be produced
    parameters_io <- lapply(params, function(x) if (!is.na(x$io)) x)
    parameters_io <- parameters_io[!sapply(parameters_io, is.null)]

    if (length(parameters_io) > 0) {
      tool_outputs <- lapply(parameters_io, function(x) {
        if (x$io == "Output" && !is.null(x$files)) {
          return(x)
        }
      })

      tool_outputs <- tool_outputs[!sapply(tool_outputs, is.null)]

      n_outputs <- length(tool_outputs)
    } else {
      n_outputs <- 0
    }

    # check that output formats are supported
    if (n_outputs > 0) {
      for (tool_output in tool_outputs) {
        check_output_format(tool_output, raster_format, vector_format)
      }
    } else {
      rlang::abort("No outputs have been specified")
      return(NULL)
    }

    # update the arguments and expected outputs for tool
    cmd_args <- sapply(params, function(param) param[["files"]])
    cmd_args <- stats::setNames(
      cmd_args, sapply(params, function(param) param[["identifier"]])
    )

    # execute system call
    msg <- run_cmd(saga_cmd, saga_config, lib, tool_cmd, cmd_args, verbose)

    # any non-zero exit status is a failure, not just status == 1; a status of
    # NA indicates the process was terminated by a signal
    if (is.na(msg$status) || msg$status != 0) {
      if (verbose) {
        message(msg$stdout)
      }

      error_msg <- msg$stderr
      if (is.null(error_msg) || !nzchar(error_msg)) {
        error_msg <- msg$stdout
      }

      if (!is.null(error_msg) && nzchar(error_msg)) {
        # SAGA concatenates [Error] blocks without newlines (and uses \r in
        # progress output); normalize so each message prints on its own line
        error_msg <- gsub("\r\n?", "\n", error_msg)
        error_msg <- gsub("\\[Error\\]", "\n[Error]", error_msg)
        error_msg <- trimws(error_msg)
      }

      rlang::abort(
        paste0(
          "saga_cmd failed with exit status ",
          crayon_style(msg$status, "bold", "red"),
          " (library = ", lib, ", tool = ", tool, ")",
          if (!is.null(error_msg) && nzchar(error_msg)) {
            paste0(":\n", error_msg)
          }
        )
      )
    }

    # load SAGA results as list of R objects
    saga_results <-
      lapply(
        tool_outputs,
        read_output,
        raster_backend = raster_backend,
        vector_backend = vector_backend,
        .intern = intern,
        .all_outputs = all_outputs
      )

    # discard nulls
    saga_results <- saga_results[!sapply(saga_results, is.null)]

    # summarize outputs
    if (length(saga_results) == 1) {
      saga_results <- saga_results[[1]]
    }

    saga_results
  }
