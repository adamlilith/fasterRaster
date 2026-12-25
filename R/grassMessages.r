#' Run a GRASS tool and capture its messages
#'
#' @description [rgrass::execGRASS()] does not return error messages on Windows, so **rgrass** is only used here to compose the command.
#'
#' @param cmd Character: Name of a **GRASS** tool.
#' @param ... Arguments for the tool, including `flags` (see [rgrass::doGRASS()]).
#'
#' @returns Character vector with the output and error messages of the tool.
#'
#' @noRd
.grassMessages <- function(cmd, ...) {

	command <- rgrass::doGRASS(cmd, ...)
	tool <- attr(command, "cmd")

	tryCatch(
		suppressWarnings(
			system2(tool, substring(command, nchar(tool) + 2L), stdout = TRUE, stderr = TRUE)
		),
		error = conditionMessage
	)

}
