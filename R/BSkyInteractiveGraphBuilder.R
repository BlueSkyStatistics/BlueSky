##############################################################################
# BlueSky Graph Builder - macOS diagnostics + hardened subprocess launcher
#
# Drop-in replacement for BSkyGraphBuilderSubprocLaunchInternal() and
# BSkyGraphBuilderSubprocLaunchMain() in BSkyInteractiveGraphBuilder.R.
# BSkyGraphBuilderInternalCore() is NOT changed.
#
# What changes vs. the future()/multisession version:
#   1. Runs the Shiny server in its own R process (callr::r_bg), so it no longer
#      shares plan() / the 2 multisession workers with the R-help HTTP server.
#   2. Passes the parent's .libPaths() to the child explicitly.
#   3. The child never launches the browser (launch.browser = FALSE). The PARENT
#      opens it after confirming the port is listening (browseURL, then
#      the macOS 'open' command as a fallback).
#   4. Child stdout/stderr go to a log file; if the child dies or never starts
#      listening, the last log lines are printed instead of a false
#      "launched" message.
#   5. Falls back to a free random port if 2468 is taken.
#   6. A watchdog in the child (ps package, every 5 s) ends it when the BlueSky R
#      session ends, so no
#      orphaned server keeps holding the port.
#
# Requires: callr (install.packages("callr")), httpuv (installed with shiny).
##############################################################################


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------
.bsky_gb_required_pkgs <- c("shiny", "ggplot2", "ggthemes", "dplyr", "plotly",
                            "scales", "shinyFiles", "shinyjs", "httpuv", "gridExtra")

# TRUE if nothing is bound to the port
.bsky_gb_port_is_free <- function(port) {
	tryCatch({ s <- serverSocket(port); close(s); TRUE }, error = function(e) FALSE)
}

# TRUE if something accepts connections on 127.0.0.1:port
.bsky_gb_port_is_listening <- function(port) {
	con <- tryCatch(suppressWarnings(
		socketConnection("127.0.0.1", port, open = "r+", blocking = TRUE, timeout = 1)),
		error = function(e) NULL)
	if (is.null(con)) return(FALSE)
	close(con)
	TRUE
}

# Evaluate expr. When quiet = TRUE, hide warnings, package start-up chatter,
# Shiny's "Warning: Error in ..." traces and console cat() noise for the
# duration of expr only; everything is restored on exit (even on error).
.bsky_gb_quietly <- function(expr, quiet = TRUE) {
	if (!isTRUE(quiet)) return(expr)
	nullcon <- file(nullfile(), open = "w")
	sink(nullcon, type = "output")
	sink(nullcon, type = "message")
	on.exit({ sink(type = "message"); sink(type = "output"); close(nullcon) }, add = TRUE)
	suppressWarnings(suppressPackageStartupMessages(suppressMessages(expr)))
}

.bsky_gb_open_browser <- function(url) {
	ok <- tryCatch({ utils::browseURL(url); TRUE }, error = function(e) FALSE)
	if (!ok && identical(Sys.info()[["sysname"]], "Darwin")) {
		ok <- tryCatch(system2("open", shQuote(url)) == 0, error = function(e) FALSE)   # macOS 'open' command, found via PATH
	}
	if (!ok) message("Could not open a browser automatically. Open this URL manually: ", url)
	invisible(ok)
}


# Save the open (non-empty) datasets to an .RData snapshot for the Graph Builder.
# Returns the file path, or NULL (with a message) if there is nothing to plot.
.bsky_gb_save_open_datasets <- function(tempDatasetRDataFilePath = c()) {
	valid_datasets <- Filter(function(df_name) {
		df <- get(df_name, envir = .GlobalEnv)
		if (!is.data.frame(df)) return(FALSE)
		all_empty <- sapply(df, function(col) {
			if (is.character(col)) all(is.na(col) | col == "") else all(is.na(col))
		})
		!all(all_empty)
	}, uadatasets$name)

	if (length(valid_datasets) == 0) {
		message("No valid datasets to launch the Graph Builder i.e. all open datasets are either all empty or NAs: ",
				paste0(uadatasets$name, collapse = ', '))
		return(NULL)
	}
	invalid_datasets <- setdiff(uadatasets$name, valid_datasets)
	if (length(invalid_datasets) > 0) {
		message("The following datasets (either all empty or all NAs) were excluded from the Graph Builder:\n",
				paste(invalid_datasets, collapse = ", "))
	}
	save_tmp_dataset_file <- if (length(tempDatasetRDataFilePath) == 0)
		paste0(tempdir(), '/bsky_open_dataframes.RData') else tempDatasetRDataFilePath
	save(list = valid_datasets, file = save_tmp_dataset_file, envir = .GlobalEnv)
	save_tmp_dataset_file
}


# ---------------------------------------------------------------------------
# Diagnostics: run this on the Mac, from the BlueSky R console, and send the
# output. It shows what a FRESH Rscript worker (what future::multisession
# starts) sees compared to the BlueSky main R session.
# ---------------------------------------------------------------------------
BSkyGraphBuilderDiagnose <- function(port = 2468) {
	cat("=== MAIN BlueSky R session ===\n")
	cat("R              :", R.version.string, "|", R.version$platform, "\n")
	cat("R.home()       :", R.home(), "\n")
	cat("Rscript exists :", file.exists(file.path(R.home("bin"), "Rscript")), "\n")
	cat("interactive()  :", interactive(), "\n")
	cat("options(browser):", format(getOption("browser")), "\n")
	cat("Port", port, "free   :", .bsky_gb_port_is_free(port), "\n")
	if (requireNamespace("future", quietly = TRUE)) {
		cat("future plan    :", paste(class(future::plan()), collapse = ", "),
			"| workers:", future::nbrOfWorkers(), "\n")
	}
	cat(".libPaths():\n"); print(.libPaths())
	main_missing <- .bsky_gb_required_pkgs[!vapply(.bsky_gb_required_pkgs,
		requireNamespace, logical(1), quietly = TRUE)]
	cat("Packages missing in MAIN session:",
		if (length(main_missing)) paste(main_missing, collapse = ", ") else "none", "\n\n")

	lib_out <- tempfile()
	script  <- tempfile(fileext = ".R")
	writeLines(c(
		sprintf("writeLines(.libPaths(), %s)", dQuote(lib_out, FALSE)),
		'cat("R              :", R.version.string, "\\n")',
		'cat("interactive()  :", interactive(), "\\n")',
		'cat("options(browser):", format(getOption("browser")), "\\n")',
		'cat(".libPaths():\\n"); print(.libPaths())',
		'for (v in c("R_HOME","R_LIBS","R_LIBS_USER","R_BROWSER","LANG","LC_ALL","TMPDIR","HOME"))',
		'  cat(sprintf("%-12s = %s\\n", v, Sys.getenv(v, "<unset>")))',
		'cat("PATH =", Sys.getenv("PATH"), "\\n")',
		'cat("open command found:", nzchar(Sys.which("open")), "\\n")',
		sprintf("pk <- c(%s)", paste(dQuote(.bsky_gb_required_pkgs, FALSE), collapse = ", ")),
		'for (p in pk) cat(sprintf("%-12s %s\\n", p, if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else "** MISSING **"))'
	), script)

	out <- tryCatch(
		system2(file.path(R.home("bin"), "Rscript"), shQuote(script), stdout = TRUE, stderr = TRUE),
		error = function(e) paste("Could not start Rscript:", conditionMessage(e)))
	cat("=== FRESH Rscript worker (what a multisession worker sees) ===\n")
	cat(out, sep = "\n")

	if (file.exists(lib_out)) {
		worker_libs <- readLines(lib_out, warn = FALSE)
		only_main <- setdiff(normalizePath(.libPaths(), mustWork = FALSE),
		                     normalizePath(worker_libs, mustWork = FALSE))
		cat("\nLibrary paths in MAIN but NOT visible to a fresh worker:",
			if (length(only_main)) "" else "none\n", sep = " ")
		if (length(only_main)) print(only_main)
	}
	invisible(NULL)
}


# ---------------------------------------------------------------------------
# Stop a running Graph Builder subprocess (if any)
# ---------------------------------------------------------------------------
BSkyGraphBuilderSubprocStop <- function() {
	if (exists("bsky_graphBuilder_subprocess_handle", envir = .GlobalEnv, inherits = FALSE)) {
		h <- get("bsky_graphBuilder_subprocess_handle", envir = .GlobalEnv)
		if (inherits(h, "process") && h$is_alive()) h$kill()
		rm("bsky_graphBuilder_subprocess_handle", envir = .GlobalEnv)
	}
	invisible(NULL)
}


# ---------------------------------------------------------------------------
# Launcher
# ---------------------------------------------------------------------------
BSkyGraphBuilderSubprocLaunchInternal <- function(tempDatasetRDataFilePath = c(), port_to_use = NULL,
		graph_area_height = 600,
		graphBuilderTitle = c("BlueSky Statistics Interactive Graph Builder"),
		open_browser = TRUE, startup_timeout_secs = 60) {

	if (!requireNamespace("callr", quietly = TRUE)) {
		message("The 'callr' package is required to launch the Graph Builder. Run: install.packages('callr')")
		return(invisible(NULL))
	}

	save_tmp_dataset_file <- .bsky_gb_save_open_datasets(tempDatasetRDataFilePath)
	if (is.null(save_tmp_dataset_file)) return(invisible(NULL))

	# ---- Already running? ----
	if (exists("bsky_graphBuilder_subprocess_handle", envir = .GlobalEnv, inherits = FALSE)) {
		old <- get("bsky_graphBuilder_subprocess_handle", envir = .GlobalEnv)
		if (inherits(old, "process") && old$is_alive()) {
			message("There is a BlueSky Statistics Graph Builder already running",
				if (exists("bsky_graphBuilder_url", envir = .GlobalEnv)) paste0(" at ", get("bsky_graphBuilder_url", envir = .GlobalEnv)) else "",
				". Close and quit that first before launching another one.")
			return(invisible(NULL))
		}
	}

	# ---- Port: preferred one if free, otherwise a random free one ----
	preferred <- if (is.null(port_to_use)) 2468L else as.integer(port_to_use)
	port <- if (.bsky_gb_port_is_free(preferred)) preferred else httpuv::randomPort()
	if (port != preferred) message("Port ", preferred, " is in use; using port ", port, " instead.")

	log_file <- file.path(tempdir(), "bsky_graphbuilder_subprocess.log")
	if (file.exists(log_file)) unlink(log_file)

	# Make the core function self-contained for serialization to the child
	core_fn <- BSkyGraphBuilderInternalCore
	environment(core_fn) <- globalenv()

	proc <- tryCatch(
		callr::r_bg(
			func = function(core, datafile, port, height, title, parent_pid) {
				# Watchdog (replaces processx supervise = TRUE / supervisor.exe, which some
				# antivirus products flag): every 5 s check that the BlueSky R process is
				# still running; if it is gone, end this Graph Builder process.
				parent <- tryCatch(ps::ps_handle(parent_pid), error = function(e) NULL)
				if (!is.null(parent)) {
					check_parent <- function() {
						alive <- tryCatch(ps::ps_is_running(parent), error = function(e) TRUE)
						if (!alive) quit(save = "no", status = 0)
						later::later(check_parent, 5)
					}
					later::later(check_parent, 5)
				}
				app <- core(tempDatasetRDataFilePath = datafile,
							graph_area_height = height,
							graphBuilderTitle = title)
				# Browser is opened by the parent process, not from here
				shiny::runApp(app, host = "127.0.0.1", port = port, launch.browser = FALSE)
			},
			args = list(core = core_fn, datafile = save_tmp_dataset_file, port = port,
						height = graph_area_height, title = graphBuilderTitle,
						parent_pid = Sys.getpid()),
			libpath   = .libPaths(),   # child sees the same packages as BlueSky
			stdout    = log_file,
			stderr    = "2>&1",
			supervise = FALSE          # no supervisor.exe; the watchdog above handles cleanup
		),
		error = function(e) {
			message("Error launching BlueSky Statistics Graph Builder: ", conditionMessage(e))
			NULL
		})
	if (is.null(proc)) return(invisible(NULL))

	# ---- Wait until the server accepts connections (or the child dies) ----
	ready <- FALSE
	deadline <- Sys.time() + startup_timeout_secs
	while (Sys.time() < deadline) {
		if (!proc$is_alive()) break
		if (.bsky_gb_port_is_listening(port)) { ready <- TRUE; break }
		Sys.sleep(0.25)
	}

	if (!ready) {
		still_alive <- proc$is_alive()
		if (still_alive) proc$kill()
		log_tail <- if (file.exists(log_file)) paste(utils::tail(readLines(log_file, warn = FALSE), 30), collapse = "\n") else "(no log written)"
		message("BlueSky Statistics Graph Builder failed to start (",
				if (still_alive) paste0("no response within ", startup_timeout_secs, "s") else "subprocess exited",
				").\nLog file: ", log_file, "\n--- last log lines ---\n", log_tail)
		return(invisible(NULL))
	}

	url <- sprintf("http://127.0.0.1:%d", port)
	assign("bsky_graphBuilder_subprocess_handle", proc, envir = .GlobalEnv)
	assign("bsky_graphBuilder_url", url, envir = .GlobalEnv)

	if (isTRUE(open_browser)) .bsky_gb_open_browser(url)
	cat(sprintf("BlueSky Statistics Graph Builder app launched in a browser. See %s in your browser.\n", url))
	invisible(url)
}


##############################################################################
# R HTML help server in a callr child process (replaces the future-based
# BSkyGetRHelpParallelHTTPServerPortNumber). Same signature and return value.
# Polls for the port file instead of a fixed Sys.sleep(1).
##############################################################################
BSkyGetRHelpParallelHTTPServerPortNumber_May_Use_LATER <- function(restartHelpServer = FALSE, stopHelpServer = FALSE,
		startup_timeout_secs = 30) {
	port_number <- 0

	if (BSkyGetRHelpHTTPServer() != "R_parallel") return(invisible(0))

	kill_existing <- function() {
		if (exists("bsky_help_server_handle", envir = .GlobalEnv, inherits = FALSE)) {
			h <- get("bsky_help_server_handle", envir = .GlobalEnv)
			if (inherits(h, "process") && h$is_alive()) h$kill()
			rm("bsky_help_server_handle", envir = .GlobalEnv)
		}
		if (exists("uadatasets.sk")) uadatasets.sk$BSkyParallelHelpHTTPServerPortNumber <- 0
	}

	if (isTRUE(stopHelpServer)) { kill_existing(); return(invisible(0)) }
	if (isTRUE(restartHelpServer)) kill_existing()

	# Already running and alive?
	if (exists("bsky_help_server_handle", envir = .GlobalEnv, inherits = FALSE) &&
		exists("uadatasets.sk") && exists("BSkyParallelHelpHTTPServerPortNumber", envir = uadatasets.sk)) {
		h <- get("bsky_help_server_handle", envir = .GlobalEnv)
		if (inherits(h, "process") && h$is_alive() &&
			as.numeric(uadatasets.sk$BSkyParallelHelpHTTPServerPortNumber) > 0) {
			return(invisible(uadatasets.sk$BSkyParallelHelpHTTPServerPortNumber))
		}
	}

	if (!requireNamespace("callr", quietly = TRUE)) {
		message("The 'callr' package is required for the R help server. Run: install.packages('callr')")
		return(invisible(0))
	}

	port_file <- tempfile("bsky_help_port_")
	log_file  <- file.path(tempdir(), "bsky_help_server_subprocess.log")
	sleep_secs <- BSkyGetHelpProcessSleepSeconds()

	proc <- tryCatch(
		callr::r_bg(
			func = function(port_file, sleep_secs, parent_pid) {
				options(help_type = "html")
				p <- tools::startDynamicHelp(NA)
				writeLines(as.character(p), port_file)
				# Keep this process alive (Sys.sleep services the HTTP server on Unix).
				# Watchdog instead of processx supervise/supervisor.exe: wake every few
				# seconds and exit once the BlueSky R process is gone.
				parent <- tryCatch(ps::ps_handle(parent_pid), error = function(e) NULL)
				repeat {
					Sys.sleep(min(5, sleep_secs))
					if (!is.null(parent) && !tryCatch(ps::ps_is_running(parent), error = function(e) TRUE))
						quit(save = "no", status = 0)
				}
			},
			args = list(port_file = port_file, sleep_secs = sleep_secs, parent_pid = Sys.getpid()),
			libpath = .libPaths(), stdout = log_file, stderr = "2>&1",
			supervise = FALSE),   # no supervisor.exe; the watchdog above handles cleanup
		error = function(e) { message("Could not start R help server: ", conditionMessage(e)); NULL })
	if (is.null(proc)) return(invisible(0))

	deadline <- Sys.time() + startup_timeout_secs
	while (Sys.time() < deadline && proc$is_alive() && !file.exists(port_file)) Sys.sleep(0.2)

	if (file.exists(port_file)) {
		port_number <- suppressWarnings(as.numeric(readLines(port_file, warn = FALSE)[1]))
		if (is.na(port_number)) port_number <- 0
	}
	if (port_number == 0) {
		if (proc$is_alive()) proc$kill()
		log_tail <- if (file.exists(log_file)) paste(utils::tail(readLines(log_file, warn = FALSE), 20), collapse = "\n") else "(no log)"
		message("R help server failed to start. Log: ", log_file, "\n", log_tail)
		return(invisible(0))
	}

	assign("bsky_help_server_handle", proc, envir = .GlobalEnv)
	if (exists("uadatasets.sk")) uadatasets.sk$BSkyParallelHelpHTTPServerPortNumber <- port_number
	invisible(port_number)
}


##############################################################################
# Fallback: run the Graph Builder IN the BlueSky R process (no subprocess).
# BlueSky is blocked until the user closes the Graph Builder (Close & Quit
# button or closing the browser tab). Needs no callr/future/Rscript.
##############################################################################
BSkyGraphBuilderBlockingLaunch <- function(tempDatasetRDataFilePath = c(), port_to_use = NULL,
		graph_area_height = 600,
		graphBuilderTitle = c("BlueSky Statistics Interactive Graph Builder"),
		open_browser = TRUE, show_warnings = FALSE) {

	save_tmp_dataset_file <- .bsky_gb_save_open_datasets(tempDatasetRDataFilePath)
	if (is.null(save_tmp_dataset_file)) return(invisible(NULL))

	preferred <- if (is.null(port_to_use)) 2468L else as.integer(port_to_use)
	port <- if (.bsky_gb_port_is_free(preferred)) preferred else httpuv::randomPort()
	if (port != preferred) message("Port ", preferred, " is in use; using port ", port, " instead.")

	quiet <- !isTRUE(show_warnings)

	# The Core loads the .RData into .GlobalEnv; remember what was there so the
	# snapshot copies don't linger in the BlueSky session afterwards.
	before <- ls(envir = .GlobalEnv, all.names = TRUE)

	app <- .bsky_gb_quietly(
		BSkyGraphBuilderInternalCore(tempDatasetRDataFilePath = save_tmp_dataset_file,
									 graph_area_height = graph_area_height,
									 graphBuilderTitle = graphBuilderTitle),
		quiet = quiet)

	cat(sprintf("BlueSky Statistics Graph Builder running at http://127.0.0.1:%d (BlueSky is paused until you close it).\n", port))
	on.exit({
		added <- setdiff(ls(envir = .GlobalEnv, all.names = TRUE), before)
		added <- added[added == "bsky_already_loaded_df_names"]   # only remove our own marker
		if (length(added)) rm(list = added, envir = .GlobalEnv)
	}, add = TRUE)

	tryCatch(
		.bsky_gb_quietly(
			shiny::runApp(app, host = "127.0.0.1", port = port,
				launch.browser = if (isTRUE(open_browser)) function(url) .bsky_gb_open_browser(url) else FALSE),
			quiet = quiet),
		error = function(e) message("Graph Builder error: ", conditionMessage(e)))

	cat("BlueSky Statistics Graph Builder closed.\n")
	invisible(NULL)
}


BSkyGraphBuilderSubprocLaunchMain <- function(tempDatasetRDataFilePath = c(), port_to_use = NULL,
		graph_area_height = 600,
		graphBuilderTitle = c("BlueSky Statistics Interactive Graph Builder"),
		open_browser = TRUE, launch_as_subprocess = TRUE, show_warnings = FALSE) {
	if (isTRUE(launch_as_subprocess)) {
		# Subprocess output already goes to a log file, so show_warnings has no
		# console effect here; the log is still available for troubleshooting.
		BSkyGraphBuilderSubprocLaunchInternal(tempDatasetRDataFilePath = tempDatasetRDataFilePath,
			port_to_use = port_to_use, graph_area_height = graph_area_height,
			graphBuilderTitle = graphBuilderTitle, open_browser = open_browser)
	} else {
		BSkyGraphBuilderBlockingLaunch(tempDatasetRDataFilePath = tempDatasetRDataFilePath,
			port_to_use = port_to_use, graph_area_height = graph_area_height,
			graphBuilderTitle = graphBuilderTitle, open_browser = open_browser,
			show_warnings = show_warnings)
	}
}


#############################################################################
# Three original function before changing callr pkg (11/16/26) to spwan child process for the shiny app
#############################################################################

BSkyGraphBuilderInternalCore <- function(tempDatasetRDataFilePath = c(), graph_area_height = 600, graphBuilderTitle = c("BlueSky Statistics Interactive Graph Builder")){
	library(shiny)
	library(ggplot2)
	library(ggthemes)
	library(dplyr)
	library(plotly)
	library(scales)
	library(shinyFiles)
	library(shinyjs)
	


	tempDatasetRDataFilePath_to_load = tempDatasetRDataFilePath
	# Helper: Only the dataset object that are opened in Bsky datagrid at the time of 
	# BluSky Graphic Builder is launched into a R subprocess (write to .RData file from the 
	# BlueSky app parent R process)
	get_dataframes <- function(load_RData_file = TRUE) { 
		if(load_RData_file){
			load_tmp_dataset_file = if(length(tempDatasetRDataFilePath_to_load) == 0)paste0(tempdir(),'/bsky_open_dataframes.RData')else tempDatasetRDataFilePath_to_load
			loaded_dfs = load(load_tmp_dataset_file, envir = .GlobalEnv)
			assign("bsky_already_loaded_df_names", loaded_dfs, envir = .GlobalEnv)
		}else{
			loaded_dfs = bsky_already_loaded_df_names
		}
		return(loaded_dfs)
	}

	ui <- fluidPage(
		shinyjs::useShinyjs(),
		tags$head(
		  tags$style(HTML("
			/* Scroll style for the Plot tab */
			#sidebar-scroll {
			  max-height: 90vh;
			  overflow-y: auto;
			  padding-right: 10px;
			}
			
			/* Scroll style for the Plot tab */
			#themes-sidebar-scroll {
			  max-height: 90vh;
			  overflow-y: auto;
			  padding-right: 10px;
			} 
			
			#download-options-sidebar-scroll { 
			  max-height: 90vh;
			  overflow-y: auto;
			  padding-right: 10px;
			}
			
			#data-filter-sidebar-scroll {
			  max-height: 90vh;
			  overflow-y: auto;
			  padding-right: 10px;
			}

			/* Bold tab titles */
			.nav-tabs > li > a {
			  font-weight: bold;
			}

			/* Debug text box styling */
			#debug_text {
			  font-size: 16px;
			  font-family: 'Courier New', monospace;
			  background-color: transparent;
			  border: none;
			  padding: 0;
			  border-radius: 0;
			  overflow-x: auto;
			}
			
			/* Force radio button label + choices aligned horizontally */
			.shiny-input-radiogroup.inline {
			  display: flex;
			  align-items: center; /* aligns title and buttons to the same vertical baseline */
			  gap: 10px; /* optional: spacing between title and first choice */
			}

			.shiny-input-radiogroup.inline .shiny-options-group {
			  display: flex;
			  align-items: center; /* keeps all choices aligned with the title */
			  margin: 0; /* remove extra spacing */
			  padding: 0;
			}

			.shiny-input-radiogroup.inline .radio {
			  margin: 0 8px 0 0; /* space between choices */
			  padding: 0;
			}
			
		  "))
		),

	titlePanel(graphBuilderTitle),
  sidebarLayout(
    sidebarPanel(
      width = 4,  # optional: set sidebar width
		# Arrange the button and tabsetPanel in a fluidRow
		#column(3,  # Allocate 3 columns for the button
               # div(
                 # style = "text-align: right; margin-top: 0px; padding-top: 0px; padding-bottom: 0px; line-height: 1;",
                 # actionButton(
                   # "quit_app",
                   # strong("Close and Quit"),
                   # style = "margin: 0px; padding: 2px 8px; font-weight: bold;
                                    # box-shadow: 2px 2px 5px rgba(0,0,0,0.3);"
                 # )
               # ),
				style = "display: flex; flex-direction: column; height: 100vh; padding-bottom: 0;",
			  
			  # Top bar: Quit Button and Plot Engine Selection
			div(
				style = "display: flex; justify-content: space-between; align-items: center; margin: 0 0 10px 0;",
				  
				div(
				  style = "display: flex; align-items: center; gap: 10px;",
				  #tags$label("Choose plot canvas:", style = "margin: 0; font-weight: bold;"),
				  tags$label(
					"Plot canvas:",
					style = "margin: 0; font-weight: bold; position: relative; top: -7px;" # move up 3px
				  ),
				  radioButtons(
					inputId = "plot_engine",
					label = NULL,  # suppress default label
					choices = c("plotly (mouseover)" = "plotly", "ggplot (static)" = "ggplot"),
					selected = "plotly",
					inline = TRUE
				  )
				),
			  
				# Quit Button stays top
				style = "text-align: right; margin: 0;",
				actionButton(
				  "quit_app",
				  strong("Close and Quit"),
				  style = "margin: 0px; padding: 2px 8px; font-weight: bold;
						   box-shadow: 2px 2px 5px rgba(0,0,0,0.3);"
				)
			  ),
        #)
		fluidRow(
			column(12,  # Allocate 12 out of 12 columns for the tabsetPanel for tab content to take the full width of the side pannel
               tabsetPanel(
                 id = "sidebar_tabs",
                 # ---- Tab 1: Plot Options ----
					tabPanel("Plots",
                          div(id = "sidebar-scroll",
                              tags$head(
                                tags$script(HTML("
                                Shiny.addCustomMessageHandler('closeWindow', function(x) {
                                window.close();
                                });
                            "))
                              ),

							# radioButtons(
							  # "plot_engine", "Choose plot type:",
							  # choices = c("ggplot", "plotly"),
							  # selected = "plotly"
							# ),
							# hr(),
							
                            selectInput("plot_type", "Select Plot Type:",
							  choices = c("Scatter" = "scatter", "Line" = "line", "Boxplot" = "box",
										  "Histogram" = "histogram", "Bar" = "bar", "Dot" = "dot", "Pie" = "pie",
										  "I-MR Chart (Individuals & Moving Range)" = "imr",
										  "Interval Plot (Mean & CI)" = "interval"),
							  selected = "scatter"
							),

							selectInput("dataset", "Choose Dataset", choices = get_dataframes()),

							uiOutput("y_ui"),
							uiOutput("x_ui"),
							uiOutput("group_ui"),

							uiOutput("position_ui"),  # for histogram and bar chart

							uiOutput("change_outlier_red_ui"),  # for boxplot
							uiOutput("line_points_ui"),  # for line chart - show data points on the line
							uiOutput("jitter_ui"),  # for scatter and boxplot
							div(style = "margin-left: 30px;", uiOutput("jitter_spread_width_ui")),

							uiOutput("scatter_smooth_ui"),
							div(style = "margin-left: 30px;", uiOutput("loess_span_ui")),
							uiOutput("smooth_se_ui"),
							div(style = "margin-left: 30px;", uiOutput("smooth_confInt_ui")),

							uiOutput("imr_sigma_ui"),
							div(style = "margin-left: 30px;", uiOutput("imr_num_sigma_ui")),

							uiOutput("interval_ci_ui"),

							hr(),
							uiOutput("dot_plot_point_size"),
							uiOutput("dot_plot_stack_up_ratio"),

							uiOutput("facet_row_ui"),
							uiOutput("facet_col_ui"),
							uiOutput("facet_wrap_ui"),
							uiOutput("facet_scales_ui"),

							conditionalPanel(
							  condition = "['scatter', 'line', 'box', 'histogram', 'bar', 'dot', 'imr', 'interval'].includes(input.plot_type)",
							  actionButton("reset_facet_values", "Clear All Facet Values")
							),

							hr(),
							uiOutput("size_ui"),
							uiOutput("shape_ui"),
							div(style = "margin-left: 30px;", uiOutput("stackratio_ui")),  # for dot plot

							hr(),
							uiOutput("x_scale_ui"),
							uiOutput("y_scale_ui"),

							hr(),
							uiOutput("hlines_ui"),
							uiOutput("hline_labels_ui"),
							uiOutput("vlines_ui"),
							uiOutput("vline_labels_ui"),

							hr(),
							hr()
                          )
					),
					
					# ---- Tab 2: Themes & Options ----
					tabPanel("Themes & Options",
					  div(
						id = "themes-sidebar-scroll",
						selectInput("plot_theme", "Select Plot Theme:",
						  choices = c(
							"Default (Grey)" = "default",

							# ggplot2 themes
							"Classic" = "ggplot2::theme_classic",
							"Minimal" = "ggplot2::theme_minimal",
							"Light" = "ggplot2::theme_light",
							"Void" = "ggplot2::theme_void",
							"Black & White" = "ggplot2::theme_bw",
							"Linedraw" = "ggplot2::theme_linedraw",
							"Grey" = "ggplot2::theme_grey",

							# ggthemes
							"Economist" = "ggthemes::theme_economist",
							"Tufte" = "ggthemes::theme_tufte",
							"Excel" = "ggthemes::theme_excel",
							"Few" = "ggthemes::theme_few",
							"WSJ" = "ggthemes::theme_wsj",
							"Solarized Light" = "solarized_light",
							#"Solarized Dark" = "solarized_dark",
							"Stata" = "ggthemes::theme_stata",
							"Base" = "ggthemes::theme_base",
							"Highcharts" = "ggthemes::theme_hc"
						  ),
						  selected = "default"
						),
						
						hr(),
						
						# Slant Angles for Axis Text
						numericInput("x_angle", "Angle to slant x-axis text values (degrees - default 0 for no slanting):", value = 0, min = 0, max = 360, step = 5),
						numericInput("y_angle", "Angle to slant y-axis text values (degrees - default 0 for no slanting):", value = 0, min = 0, max = 360, step = 5),

						hr(),
						
						# Optional Plot Title and Axis Labels
						textInput("plot_title", "Plot Title (optional):", ""),
						textInput("x_axis_label", "X-axis Label (optional):", ""),
						textInput("y_axis_label", "Y-axis Label (optional):", ""),

						hr(),
						
						selectInput("axis_date_format", "Date Format for Date/Time axis",
						  choices = c("", 
								  "%Y-%m-%d (fullyear-month-day)" = "%Y-%m-%d", 
					              "%m-%d-%Y (month-day-fullyear)" = "%m-%d-%Y", 
								  "%d-%m-%Y (day-month-fullyear)" = "%d-%m-%Y", 
								  "%Y-%m (fullyear-month)" = "%Y-%m", 
								  "%m-%Y (month-fullyear)" = "%m-%Y", 
								  "%m-%d (month-day)" = "%m-%d", 
								  "%d-%m (day-month)" = "%d-%m",
								  "%b-%d (short month name-day of the month)" = "%b-%d", 
								  "%d-%b (day of the month-short month name)" = "%d-%b",
								  "%m (month only as number)" = "%m",
								  "%b (month only as short month name)" = "%b",
								  "%B (month only as full month name)" = "%B",
								  "%Y (year only as four digit year)" = "%Y",
								  "%y (year only as two digit year)" = "%y",
								  "%d (day only as zero-padded number)" = "%d",
								  "%a (weekday short name)" = "%a",
								  "%A (weekday full name)" = "%A"
							),
							 selected = ""
						),
						selectInput("axis_time_format", "Time Format for Date/Time axis",
						  choices = c("", 
								  "%H:%M", 
								  "%H:%M:%S", 
								  "%H"
							),
							 selected = ""
						),
						hr(),
						selectInput("legends_pos", "Show Legends and if so, position of Legends",
						  choices = c(
								  "Right" = "right", 
								  "Left" = "left", 
								  "Top" = "top",
								  "Bottom" = "bottom",
								  "Do not show" = "none"
							),
							 selected = "right"
						),
						hr(),
						hr(),
						hr(),
						hr(),
						hr(),
						hr(),
						hr()
					  )
					),

					# ---- Tab 3: Data filters ----
					tabPanel("Download Options",
					  div(
					    id = "download-options-sidebar-scroll",
						#style = "height: 100%; display: flex; flex-direction: column;",
						# tags$h2("Static Labels"),
						# tags$p("This is a simple paragraph label."),
						# tags$strong("This is a bold label."),
						# tags$em("This is an italicized label."),
						
						tags$strong("Select directory to save (plot image, clicked points data table, etc.)"),
						shinyDirButton("directory", "Click to Browse Directory", "Choose Dir"),
						verbatimTextOutput("chosen_directory"),
						
					  conditionalPanel(
						condition = "['scatter'].includes(input.plot_type)",
						hr(),
						textInput("file_name", "File name to save the clicked points data (only for scatter plot):", "clicked_data_"),
						radioButtons("file_type", "Choose File Type:",
						  choices = c("CSV" = "csv", "RData" = "rdata"),
						  selected = "csv", inline = TRUE
						)
					  ),
					  
					  # Default width = 8, height = 6, dpi = 300
					    hr(),
						tags$strong("The following options are only applicable for the downloaded plot image"),
						hr(),
						numericInput("downloaded_plot_width", "Downloaded plot width", value = 8, min = 0.1), #, step = 0.1)
						numericInput("downloaded_plot_height", "Downloaded plot height", value = 6, min = 0.1), #, step = 0.1)
						#textInput("downloaded_plot_width", "Downloaded plot width", "8"),
						#textInput("downloaded_plot_height", "Downloaded plot height", "6"),
						selectInput(
							inputId = "downloaded_plot_height_width_units",
							label = "Downloaded plot width height unit",
							choices = c("in", "cm", "mm", "px"),
							selected = "in"
						),
						#textInput("downloaded_plot_resolution", "Downloaded plot resolution (dpi)", "300"),
						#textInput("downloaded_plot_scale", "Downloaded plot scale", "1"),
						numericInput("downloaded_plot_resolution", "Downloaded plot resolution (dpi)", value = 300, min = 0.1), #, step = 0.1)
						numericInput("downloaded_plot_scale", "Downloaded plot scale", value = 1, min = 0.1), #, step = 0.1)
						textInput("downloaded_plot_background_color", "Downloaded plot background color (e.g., white, transparent, grey95)", "white"),
						#hr(),
						tags$strong("Downloaded plot dimensions in pixels"),
						textOutput("calculated_dimensions"),
						hr(),
						hr(),
						hr(),
						hr()
					  )
					),
					
					# ---- Tab 4: Data filters ----
					tabPanel("Data Filters",
					  div(
					    id = "data-filter-sidebar-scroll",
						#style = "height: 100%; display: flex; flex-direction: column;",
						hr(),
						uiOutput("filter_column_selector"),
						div(style = "flex-grow: 1; overflow-y: auto;",
							uiOutput("filters_ui")
						),
						hr(),
						actionButton("reset_filters", "Clear Filters"),
						hr(),
						hr(),
						hr(),
						hr(),
						hr()
					  )
					)

               )

			)
		)
    ),

	mainPanel(
		#plotlyOutput("plot", height = paste0(graph_area_height,"px")), #"600px" 
		conditionalPanel(
			condition = "input.plot_engine == 'ggplot'",
			plotOutput("ggplot_canvas", height = paste0(graph_area_height, "px"))
		),
		conditionalPanel(
			condition = "input.plot_engine == 'plotly'",
			plotlyOutput("plotly_canvas", height = paste0(graph_area_height, "px"))
		),
  
		tags$div( # Container for the flex items
			style = "display: flex; justify-content: flex-end; align-items: center;", # Align download elements to the right and center vertically
			tags$div( # Container for conditional header (left-aligned)
				style = "margin-right: auto;", # Push this div to the left
				conditionalPanel(
					condition = "['scatter'].includes(input.plot_type) && output.has_selected_rows",
					tags$div( # Conditional header content
						style = "display: flex; align-items: center; gap: 10px;",
						tags$strong(textOutput("clicked_rows_label", inline = TRUE)),
						actionButton("clear_table", "Clear Click Table"),
						actionButton("save_table", "Save Clicked Data")
					)
				)
			),
			uiOutput("download_section")
			# tags$div( # Container for download elements (right-aligned)
				# style = "display: flex; align-items: center; gap: 10px;",
				# #downloadButton("download_plot", "Download Plot"),
				# #downloadButton("download_plot", "Download Plot", disabled = TRUE),
				# # Tooltip-enabled wrapper
				  # tags$div(
					# title = "Please select a directory to enable download",  # tooltip text
					# downloadButton("download_plot", "Download Plot")
				  # ),
				# selectInput(
					# inputId = "image_format",
					# label = "",
					# choices = c("PNG" = "png", "PDF" = "pdf", "SVG" = "svg", "JPEG" = "jpeg"),
					# selected = "png",
					# width = "100px" # Adjust as needed
				# )
			# )
		),
		conditionalPanel( # Place the table separately
			condition = "['scatter'].includes(input.plot_type) && output.has_selected_rows",
			tableOutput("click_table")
		),
		verbatimTextOutput("debug_text"),
		#actionButton("save_full_html", "Save Output as HTML"),
		# Add CSS to adjust the height of the select input AND the download button
		tags$head(
		  tags$style(HTML("
			.selectize-input {
			  height: 34px;  /* Adjust this value to match your desired height */
			}
			#download_plot { /* Target the download button by its ID */
			   height: 34px; /* Set the same height as the select input */
			}
		  "))
		)
	)
  )
)



	server <- function(input, output, session) {
	
		#bsky_temp_df_global = NULL
		
		# This handles manual X click on browser window/tab to close
		session$onSessionEnded(function() {
			stopApp()
		})
		
		# This handles manual quit button close
		observeEvent(input$quit_app, {
			session$sendCustomMessage("closeWindow", list())
			stopApp()
		})
		
		# Keep session alive
		observe({
		invalidateLater(5 * 60 * 1000, session)  # every 5 minute
		cat("Session ping to keep alive\n")
		})
		
		###########################################################################
		# Show the calculated downloaded image dimension in pixels 
		###########################################################################
		output$calculated_dimensions <- renderText({
			  req(input$downloaded_plot_width, input$downloaded_plot_height, 
				  input$downloaded_plot_resolution, input$downloaded_plot_scale,
				  input$downloaded_plot_height_width_units)

			  # effective size after scaling
			  width_eff  <- input$downloaded_plot_width  * input$downloaded_plot_scale
			  height_eff <- input$downloaded_plot_height * input$downloaded_plot_scale

			  if (input$downloaded_plot_height_width_units %in% c("in", "cm", "mm")) {
				# Convert everything to inches before applying dpi
				width_in <- switch(input$downloaded_plot_height_width_units,
								   "in" = width_eff,
								   "cm" = width_eff / 2.54,
								   "mm" = width_eff / 25.4)
				height_in <- switch(input$downloaded_plot_height_width_units,
									"in" = height_eff,
									"cm" = height_eff / 2.54,
									"mm" = height_eff / 25.4)

				px_w <- round(width_in  * input$downloaded_plot_resolution)
				px_h <- round(height_in * input$downloaded_plot_resolution)

				paste0("Effective size: ", round(width_in, 2), "x", round(height_in, 2), " inch @ ",
					   input$downloaded_plot_resolution, " dpi\n",
					   " = ", px_w, "x", px_h, " Pixel")
			  } else if (input$downloaded_plot_height_width_units == "px") {
				px_w <- round(width_eff)
				px_h <- round(height_eff)
				paste0("Pixel dimensions: ", px_w, "x", px_h, " (resolution field ignored)")
			  }
		})
		
		###########################################################################
		
		current_plot_obj <- reactiveVal(NULL)  # holder
		
		selected_rows <- reactive({
		  df <- filtered_data()
		  sel <- df[df$row_id %in% selected_ids(), ]  # selected_ids() should already be defined in your app
		  if (nrow(sel) == 0) return(NULL)
		  sel
		})
		
		observeEvent(input$save_full_html, {
		  #req(current_plot_obj())  # Your reactive plot and table
		  req(current_plot_obj())  # Require the plot only — that's essential

		  # Allow clicked_table to be NULL
		  clicked_tbl <- tryCatch({
			selected_rows()
		  }, error = function(e) NULL)
		  
		  debug_txt <- tryCatch({
			  get_debug_text()
		  }, error = function(e) "")

		  #tmp_file <- tempfile(fileext = ".html")
		  output_report_file = "C:\\Users\\mashe\\OneDrive\\Documents\\Documents\\workfolder\\Graph builder files\\Bsky_Graph_Builder_output.html"

		 #showNotification(paste("Input file ", output_report_file))
		 
			Sys.setenv(RSTUDIO_PANDOC = "C:/Program Files/Pandoc")
			#rmarkdown::pandoc_available() # Should return TRUE
			#rmarkdown::pandoc_version()

		  rmarkdown::render(
			input = "C:\\Users\\mashe\\OneDrive\\Documents\\Documents\\workfolder\\Graph builder files\\Bsky_Graph_Builder_output_template.Rmd",
			output_file = output_report_file,
			params = list(
			  plot_obj = current_plot_obj(),
			  clicked_table = clicked_tbl,
			  debug_text = debug_txt
			),
			envir = new.env(parent = globalenv())
		  )

		  # Optional: Offer a download
		  showNotification(paste("Output HTML saved at", output_report_file), type = "message")
		  #browseURL(output_report_file)  # Automatically opens it in browser
		})
		
		output$has_selected_rows <- reactive({
		  df <- filtered_data()
		  nrow(df[df$row_id %in% selected_ids(), ]) > 0
		})
		
		outputOptions(output, "has_selected_rows", suspendWhenHidden = FALSE)
		
		# To capture the point details when clicked on the points on Scatter and Line plots
		clicked_points <- reactiveVal(data.frame())
		
		# Cache for interval plot summary — used by renderPlotly to add correct annotations
		iv_summary_cache <- reactiveVal(NULL)
		
		###########################################################################
		
		# Setup for shinyFiles directory selection
		roots <- c(home = normalizePath("~"), root = "/")  # adjust for Windows if needed
		
		#shinyDirChoose(input, "directory", roots = c(home = normalizePath("~")), session = session)
		#shinyDirChoose(input, "directory", roots = list(home = normalizePath("~"), root = "/"), session = session, defaultRoot = "home")
		#shinyDirChoose(input, "directory", roots = c(root = "/"), session = session)
		shinyDirChoose(input, "directory", roots = roots, session = session, defaultRoot = "home")
		#shinyFileChoose(input, "directory", roots = roots, session = session, defaultRoot = "home", selectFolder = TRUE)
		#shinyFileChoose(input, "directory", roots = c(home = normalizePath("~")), session = session, selectFolder = TRUE)


		chosen_dir <- reactiveVal(NULL)

		observeEvent(input$directory, {
		  if (!is.integer(input$directory)) {
			#path <- parseDirPath(c(home = normalizePath("~")), input$directory)
			path <- parseDirPath(roots, input$directory)
			chosen_dir(path)
			
			#path <- parseFilePaths(c(home = normalizePath("~")), input$directory)
			#chosen_dir(as.character(path$datapath))  # extract actual folder path
		 }
		})

		output$chosen_directory <- renderText({
		  dir <- chosen_dir()
		  if (is.null(dir)) "No directory selected (the selected directory will appear here)"
		  else paste("Directory:", dir)
		})
		
		###########################################################################

		# The following steps are needed to reset the ref line UI elements
		# Since UI elements cannot be reset unless they are visible for a plot_type being
		# used to determine the different refline UI elements to be visible
		
		# Step 1: Internal storage (internal trick needed since 
		# standard reset event mechanism does not work
		current_hlines <- reactiveVal("")
		current_hline_labels <- reactiveVal("")
		current_vlines <- reactiveVal("")
		current_vline_labels <- reactiveVal("")

		# Step 2: Watch inputs if they exist
		observe({
		  if (!is.null(input$hlines)) {
			current_hlines(input$hlines)
		  } else {
			current_hlines("")
		  }
		  
		  if (!is.null(input$hline_labels)) {
			current_hline_labels(input$hline_labels)
		  } else {
			current_hline_labels("")
		  }
		  
		  if (!is.null(input$vlines)) {
			current_vlines(input$vlines)
		  } else {
			current_vlines("")
		  }
		  
		  if (!is.null(input$vline_labels)) {
			current_vline_labels(input$vline_labels)
		  } else {
			current_vline_labels("")
		  }
		})

		# Hard reset based on the plot_type - specially these plot type hide
		# one or more ref line UI elements whcih cannot be reset thouse
		# standard reset machanism if UI element(s) is not visible for a plot type
		observeEvent(input$plot_type, {
		  if (input$plot_type %in% c("box", "bar", "histogram", "dot", "pie", "imr", "interval")) {
			current_hlines("")
			current_vlines("")
			current_hline_labels("")
			current_vline_labels("")
		  }
		})

		
		get_debug_text <- function() {
		  df <- current_data()

		  capture.output({
			  cat("Current Selections:\n")
			  cat("plot_type =", input$plot_type)
			  cat(", dataset =", input$dataset, "\n")
			  #cat(", dataset_class =", class(df), "\n")

			  if (!is.null(input$x_var) && input$x_var != "" && input$x_var %in% names(df)&& !(input$plot_type %in% c("pie"))) {
				cat("x_variable =", input$x_var, ", x_type =", class(df[[input$x_var]]),"\n")
				if (is.numeric(df[[input$x_var]])) {
				  cat("  x_min =", round(min(df[[input$x_var]], na.rm = TRUE),4),
					  ", x_max =", round(max(df[[input$x_var]], na.rm = TRUE),4),
					  ", x_mean =", round(mean(df[[input$x_var]], na.rm = TRUE),4),
					  ", x_median =", round(median(df[[input$x_var]], na.rm = TRUE),4),
					  ", x_stdDev =", round(sd(df[[input$x_var]], na.rm = TRUE),4),
					  ", x_obs =", length(df[[input$x_var]]),
					  ", x_NAs =", sum(is.na(df[[input$x_var]])), "\n")
				} else if (is.character(df[[input$x_var]])|| is.factor(df[[input$x_var]])) {
				  cat("  x_unique =", length(unique(df[[input$x_var]][!is.na(df[[input$x_var]])])),
					  ", x_obs =", length(df[[input$x_var]]),
					  ", x_NAs =", sum(is.na(df[[input$x_var]])), "\n")
				}else if (inherits(current_data()[[input$x_var]], c("Date", "POSIXct"))) {
				  cat("  x_min =", format(min(df[[input$x_var]], na.rm = TRUE)),
					  ", x_max =", format(max(df[[input$x_var]], na.rm = TRUE)),
					  ", x_median =", format(median(df[[input$x_var]], na.rm = TRUE)),
					  ", x_obs =", length(df[[input$x_var]]), 
					  ", x_NAs =", sum(is.na(df[[input$x_var]])), "\n")
				}
			  }

			  #if (!is.null(input$y_var) && input$y_var != "" && input$y_var %in% names(df) && !(input$plot_type %in% c("histogram", "bar", "dot", "pie"))) {
			  if (!is.null(input$y_var) && input$y_var != "" && input$y_var %in% names(df) && !(input$plot_type %in% c("histogram", "dot", "pie"))) {
				cat("y_variable =", input$y_var, ", y_type =", class(df[[input$y_var]]),"\n")
				if (is.numeric(df[[input$y_var]])) {
				  cat("  y_min =", round(min(df[[input$y_var]], na.rm = TRUE),4),
					  ", y_max =", round(max(df[[input$y_var]], na.rm = TRUE),4),
					  ", y_mean =", round(mean(df[[input$y_var]], na.rm = TRUE),4),
					  ", y_median =", round(median(df[[input$y_var]], na.rm = TRUE),4),
					  ", y_stdDev =", round(sd(df[[input$y_var]], na.rm = TRUE),4),
					  ", y_obs =", length(df[[input$y_var]]),
					  ", y_NAs =", sum(is.na(df[[input$y_var]])), "\n")
				} else if (is.character(df[[input$y_var]])|| is.factor(df[[input$y_var]])) {
				  cat("  y_unique =", length(unique(df[[input$y_var]][!is.na(df[[input$y_var]])])),
					  ", y_obs =", length(df[[input$y_var]]),
					  ", y_NAs =", sum(is.na(df[[input$y_var]])), "\n")
				}else if (inherits(current_data()[[input$y_var]],  c("Date", "POSIXct"))) {
					cat("  y_min =", format(min(df[[input$y_var]], na.rm = TRUE)),
						", y_max =", format(max(df[[input$y_var]], na.rm = TRUE)),
						", y_median =", format(median(df[[input$y_var]], na.rm = TRUE)),
						", y_obs =", length(df[[input$y_var]]),
						", y_NAs =", sum(is.na(df[[input$y_var]])), "\n")
				}
			  }

			if (!is.null(input$group_var) && input$group_var != "" && input$group_var %in% names(df)) {
			  cat("group_variable =", input$group_var, ", group_type =", class(df[[input$group_var]]), "\n")
			  cat("  group_obs =", length(df[[input$group_var]]),
				", group_NAs =", sum(is.na(df[[input$group_var]])), "\n")
			}
			  cat("row_facet_variable =", input$facet_row)
			  cat(", column_facet_variable =", input$facet_col)
			  cat(", wrap_facet_variable =", input$facet_wrap, "\n")
			  cat("x_axis_scale =", input$x_scale)
			  cat(", y_axis_scale =", input$y_scale)
		  })
		}
		
		output$debug_text <- renderPrint({
		  cat(get_debug_text(), sep = "\n")
		})  
	  

		# current_data holds the all the data for the dataset that has been curently selected 
		current_data <- reactive({
			req(input$dataset)
			df = get(input$dataset, envir = .GlobalEnv)
			df
		})

		observe({
			updateSelectInput(session, "dataset", choices = get_dataframes(load_RData_file = FALSE))
		})

		observeEvent(input$reset_filters, { 
			updateSelectInput(session, "filter_columns", selected = character(0))
		})
	  

		# For hsitogram and par chart to chow choices for stacked or side-by-side 
		# if a group variable is chosen
		output$position_ui <- renderUI({
		req(input$plot_type)
		  if (input$plot_type %in% c("bar", "histogram")) {
			selectInput(
			  "position", 
			  "Bar/Histogram Positioning (stacked or side-by-side)", 
			  choices = c("stack", "dodge"),
			  selected = "dodge"
			)
		  } else {
			return(NULL)
		  }
		}) 
		
		# Boxplot option - checkbox whether to remove outlier points
		output$change_outlier_red_ui <- renderUI({
		req(input$plot_type == 'box')
		  checkboxInput(
			"change_outlier_red", 
			"Show Outlier Points Red", 
			value = FALSE
		  ) 
		})
	  
		# First: render dropdown for smoothing method
		#Shiny does not show "" selection in the dropdown list unfortunately
		output$scatter_smooth_ui <- renderUI({
		req(input$plot_type)
		  if (input$plot_type %in% c("scatter")) {
			selectInput(
			  "scatter_smooth", 
			  "Select a Fit (Smoothing) model", 
			  choices = c("", "lm", "glm", "gam", "loess"),
			  #choices = c("lm", "glm", "gam", "loess", "None" = ""),
			  selected = ""
			  #choices = c("None" = "", "lm" = "lm", "glm" = "glm", "gam" = "gam", "loess" = "loess"),
			  #selected = input$scatter_smooth %||% ""
			)
		  } else {
			return(NULL)
		  }
		})
	  

		# Render LOESS span slider only when "loess" fitted line is selected
		output$loess_span_ui <- renderUI({
		req(input$plot_type == 'scatter', input$scatter_smooth == "loess")
		  sliderInput(
			"loess_span", 
			"Span", 
			min = 0.10, 
			max = 0.90, 
			value = 0.75, 
			step = 0.05
		  )
		}) 
	  
		# Render checkbox to show or not the ConfInt around the fitted line
		output$smooth_se_ui <- renderUI({
		req(input$plot_type == 'scatter', input$scatter_smooth != '')
		  checkboxInput(
			"std_error_band", 
			"Show ConfInt Band", 
			value = FALSE
		  ) 
		})
	  
		# Render the ConfInt selection slider around the fitted line if only the above checkbox is selected
		output$smooth_confInt_ui <- renderUI({
		req(input$plot_type == 'scatter', input$scatter_smooth != '', input$std_error_band == TRUE)
		   sliderInput(
			"smooth_confInt", 
			"ConfInt", 
			min = 0.50, 
			max = 0.9999, 
			value = 0.95, 
			step = 0.0001
		  )
		})
		
		# IMR chart: render sigma method selector
		output$imr_sigma_ui <- renderUI({
		  req(input$plot_type == 'imr')
		  selectInput(
			"imr_sigma_method",
			"Control Limit Method",
			choices = c(
			  "3-Sigma (standard)" = "3sigma",
			  "Custom number of sigmas" = "custom"
			),
			selected = "3sigma"
		  )
		})
		
		# IMR chart: render number-of-sigmas input only when custom is chosen
		output$imr_num_sigma_ui <- renderUI({
		  req(input$plot_type == 'imr', input$imr_sigma_method == 'custom')
		  numericInput(
			"imr_num_sigmas",
			"Number of Sigmas for Control Limits",
			value = 3,
			min = 1,
			max = 6,
			step = 0.5
		  )
		})
		
		# Interval plot: confidence level slider
		output$interval_ci_ui <- renderUI({
		  req(input$plot_type == 'interval')
		  sliderInput(
			"interval_ci",
			"Confidence Interval Level",
			min   = 0.50,
			max   = 0.9999,
			value = 0.95,
			step  = 0.0001
		  )
		})
		
		# For Scatter, Box and Interval plot jitter points
		# Render checkbox to show or not the jitter points for box plot
		# Line chart option - checkbox whether to show the individual data points on the line
		output$line_points_ui <- renderUI({
		req(input$plot_type == 'line')
		  checkboxInput(
			"line_show_points",
			"Show Data Points on the Line",
			value = TRUE
		  )
		})

		output$jitter_ui <- renderUI({
		req(input$plot_type %in% c('scatter','box','interval'))
		  checkboxInput(
			"jitter", 
			"Show Jitter Points", 
			value = if (input$plot_type == 'interval') TRUE else FALSE
		  ) 
		})
	  
		# Render the ConfInt selection slider around the fitted line if only the above checkbox is selected
		output$jitter_spread_width_ui <- renderUI({
		req(input$plot_type %in% c('scatter','box','interval'), input$jitter == TRUE)
		   sliderInput(
			"jitter_spread_width", 
			"Jitter Point Spread Width", 
			min = 0, 
			max = 1, #0.4, 
			value = 0.1, 
			step = 0.05
		  )
		})
		
		# Render the spread selection slider for the dot plot points to spread vertically
		# output$stackratio_ui<- renderUI({
		# req(input$plot_type %in% c('dot'))
		   # sliderInput(
			# "stackratio", 
			# "Enter a positive number (default 6) to spread the points vertically", 
			# min = 0, 
			# max = 10, 
			# value = 6, 
			# step = 1
		  # )
		# })
		
		
		# Use the following if the slider to choose confint value to be changed to a input text box
		# output$smooth_confInt_ui <- renderUI({
		# req(input$plot_type == 'scatter', input$scatter_smooth != '', input$std_error_band == TRUE)
		  # numericInput(
			# "smooth_confInt_ui", 
			# "ConfInt", 
			# min = 0.50, 
			# max = 0.9999, 
			# value = 0.95, 
			# step = 0.0001
		  # )
		# })


		output$x_scale_ui <- renderUI({
		  req(input$plot_type)
		  if (input$plot_type %in% c("dot", "pie", "imr", "interval")) return(NULL)
		  selectInput(
				"x_scale", 
				"X Axis Scale", 
				choices = c(
				  "Do not transform" = "continuous",
				  "Log10" = "log10",
				  "Log2" = "log2",
				  "Log" = "log"
				),
				selected = "continuous"
			)	
		})

		output$y_scale_ui <- renderUI({
		  req(input$plot_type)
		  if (input$plot_type %in% c("dot", "pie", "imr", "interval")) return(NULL)
		  selectInput("y_scale", 
					  "Y Axis Scale", 
					  choices = c(
						  "Do not transform" = "continuous",
						  "Log10" = "log10",
						  "Log2" = "log2",
						  "Log" = "log"
						), 
					  selected = "continuous")
		})

		output$dot_plot_point_size <- renderUI({
		  req(input$plot_type)
		  if (!input$plot_type %in% c("dot")) return(NULL)
		  numericInput("dot_plot_point_size", "Size of dot points", value = 1, min = 1) #, step = 0.1)
		})
		
		output$dot_plot_stack_up_ratio <- renderUI({
		  req(input$plot_type)
		  if (!input$plot_type %in% c("dot")) return(NULL)
		  numericInput("dot_plot_stack_up_ratio", "Spread the stacked points vertically", value = 4, min = 1) #, step = 0.1)
		})
	  
		# Trigger the following code whenever a dataset selection change occurs from the dataset selection dropdown
		observeEvent(input$dataset, {
			data_vars <- names(current_data()) 
			
			#########################################################################
			# The following was put in place to overcome the issue of plot (besides x and y axis labels only) 
			# not being drawn after changing dataset but not changing the plot type the for histogram and bar i.e. 
			# for the plot_type only when x-var is used but no y-var. 
			# The following statement forces the plot type to reset to scatter for any dataset changes
			# so user is forced, not ideal user experience, to change the plot type to hsitogram, bar, or pie
			# for the plot to be shown correctly
			#########################################################################
			updateSelectInput(session, "plot_type", selected = "scatter")
			
			updateSelectInput(session, "facet_row", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_col", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_wrap", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_scales", selected = "fixed")
			#updateRadioButtons(session, "facet_type", selected = "grid")

			# Reset all the UI elements for the reflines (only works when any given UI element is visible
			# The hidden UI elements cannot be reset through this mechanism 
			updateTextInput(session, "hlines", value = "")
			updateTextInput(session, "hline_labels", value = "")
			updateTextInput(session, "vlines", value = "")
			updateTextInput(session, "vline_labels", value = "")

			# Reset axis scales when dataset selection changes
			updateSelectInput(session, "x_scale", selected = "continuous")
			updateSelectInput(session, "y_scale", selected = "continuous")
			updateSelectInput(session, "scatter_smooth", selected = "")
			#updateSelectInput(session, "scatter_smooth", choices = c("None" = "", "lm" = "lm", "glm" = "glm", "gam" = "gam", "loess" = "loess"), selected = input$scatter_smooth %||% "")

			if (!is.null(input$change_outlier_red)) {
				updateCheckboxInput(session, "change_outlier_red", value = FALSE) 
			}
			
			if (!is.null(input$jitter)) {
				updateCheckboxInput(session, "jitter", value = FALSE)
			}
			
			updateNumericInput(session, "x_angle", value = 0)
			updateNumericInput(session, "y_angle", value = 0)

			updateTextInput(session, "plot_title", value = "")
			updateTextInput(session, "x_axis_label", value = "")
			updateTextInput(session, "y_axis_label", value = "")
  
			updateSelectInput(session, "filter_columns", selected = character(0))

			#Reset the current selection print output
			verbatimTextOutput("debug_text")

			# Reset internal values that trigger plot and debug logic
			#output$plot <- renderPlotly({ return(NULL) })
			#output$debug_text <- renderPrint({ return(NULL) })
			
			#Clearing the clicked points table
			selected_ids(integer(0))
		})
	  
		# Trigger the following code whenever a plot type selection change occurs from the plot type selection dropdown
		observeEvent(input$plot_type, {
			data_vars <- names(current_data())

			updateSelectInput(session, "facet_row", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_col", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_wrap", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_scales", selected = "fixed")
			#updateRadioButtons(session, "facet_type", selected = "grid")

			updateTextInput(session, "hlines", value = "")
			updateTextInput(session, "hline_labels", value = "")
			updateTextInput(session, "vlines", value = "")
			updateTextInput(session, "vline_labels", value = "")

			if (!is.null(input$change_outlier_red)) {
			updateCheckboxInput(session, "change_outlier_red", value = FALSE)
			}
			
			if (!is.null(input$jitter)) {
				updateCheckboxInput(session, "jitter", value = FALSE)
			}

			# if (!(input$plot_type %in% c("scatter", "line", "box"))) {
			# updateTextInput(session, "hlines", value = "")
			# updateTextInput(session, "hline_labels", value = "")
			# }

			# if (!(input$plot_type %in% c("scatter", "line"))) {
			# updateTextInput(session, "vlines", value = "")
			# updateTextInput(session, "vline_labels", value = "")
			# }
			
			updateNumericInput(session, "x_angle", value = 0)
			updateNumericInput(session, "y_angle", value = 0)

			updateTextInput(session, "plot_title", value = "")
			updateTextInput(session, "x_axis_label", value = "")
			updateTextInput(session, "y_axis_label", value = "")

			# Reset internal values that trigger plot and debug logic
			verbatimTextOutput("debug_text")
			#output$plot <- renderPlotly({ return(NULL) })
			#output$debug_text <- renderPrint({ return(NULL) })
			
			#Clearing the clicked points table
			selected_ids(integer(0))
		})
	  
		#facet_resetting <- reactiveVal(FALSE)
		
		observeEvent(input$reset_facet_values, { 
			#facet_resetting(TRUE)
			
			# example best practice of a failsafe check. If it fails it will not proceed any further within this observeEvent() 
			validate(
				need(current_data(), "No dataset selected or available.")
			)
			
			data_vars <- names(current_data())
			
			updateSelectInput(session, "facet_row", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_col", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_wrap", choices = c("", data_vars), selected = "")
			updateSelectInput(session, "facet_scales", selected = "fixed")
			#updateRadioButtons(session, "facet_type", selected = "grid")
			
			# Delay to allow inputs to settle
			#later::later(function() facet_resetting(FALSE), 0.1)
		})
		
		gen_var_ui <- function(var_id, label) {
			renderUI({
				req(input$dataset, input$plot_type)
				
				########################
				# Custom logic: which inputs to skip/hide from the UI for specific plot types
				#############
				
				if (var_id %in% c("x_var", "y_var", "x_scale", "y_scale", "facet_row","facet_col","facet_wrap") && input$plot_type == "pie") {
				  return(NULL)
				}
				
				# IMR chart: hide grouping, size, shape, vlines — not applicable to SPC.
				# Facets ARE supported: limits are recomputed per facet panel automatically.
				if (input$plot_type == "imr" &&
					var_id %in% c("group_var", "size_var", "shape_var", "vlines", "vline_labels")) {
				  return(NULL)
				}
				
				# Interval plot: x = categorical grouping, y = numeric response.
				# Hide size, shape, vlines (not applicable).
				# x_var and y_var are both required; group_var, facets, hlines all supported.
				if (input$plot_type == "interval" &&
					var_id %in% c("size_var", "shape_var", "vlines", "vline_labels")) {
				  return(NULL)
				}
				
				#if (var_id %in% c("y_var") && (input$plot_type %in% c("histogram", "bar", "dot"))) {
				if (var_id %in% c("y_var") && (input$plot_type %in% c("histogram", "dot"))) {
				  return(NULL)
				}
				
				if (var_id %in% c("size_var", "shape_var") && input$plot_type != "scatter") {
				  return(NULL)
				}
				
				if (var_id %in% c("hlines", "hline_labels")) {
					#if (!(input$plot_type %in% c("scatter", "line", "box"))) {
					if (!(input$plot_type %in% c("scatter", "line", "box", "bar", "histogram", "imr", "interval"))) {
					  return(NULL)
					} else {
					  return(textInput(var_id, label))
					}
				}
			  
				if (var_id %in% c("vlines", "vline_labels")) {
					if (!(input$plot_type %in% c("scatter", "line"))) {
					  return(NULL)
					} else {
					  return(textInput(var_id, label))
					}
				}

				# Default for other variables
				choices <- c("", names(current_data()))
				
				# Context-aware label for IMR chart
				effective_label <- label
				if (input$plot_type == "imr") {
				  if (var_id == "y_var") effective_label <- "Y Variable - Measurement (required for I-MR)"
				  if (var_id == "x_var") effective_label <- "X Variable - Index or Label (optional for I-MR)"
				}
				# Context-aware label for Line chart (X is optional)
				if (input$plot_type == "line" && var_id == "x_var") {
				  effective_label <- "X Variable (optional for Line - if blank, rows are plotted in dataset order by ID)"
				}
				# Context-aware label for Interval plot
				if (input$plot_type == "interval") {
				  if (var_id == "y_var")     effective_label <- "Y Variable - Numeric Response (required)"
				  if (var_id == "x_var")     effective_label <- "X Variable - Categorical Grouping (required)"
				  if (var_id == "group_var") effective_label <- "Grouping Variable - Color by Category (optional)"
				}
				
				selectInput(var_id, effective_label, choices = choices, selected = "")
			})
		}

		# Even though the following code block is not wrapped in observe() or observeEvent(), 
		# those output$... <- renderUI(...) calls are reactive blocks evaluated and re-evaluated 
		# automatically by Shiny based on the reactive dependencies inside gen_var_ui()
		# i.e. effectively it is doing output$x_ui <- renderUI({ ... })
		output$x_ui <- gen_var_ui("x_var", "X Variable")
		output$y_ui <- gen_var_ui("y_var", "Y Variable")
		output$group_ui <- gen_var_ui("group_var", "Grouping Variable (Category)")
		output$facet_row_ui <- gen_var_ui("facet_row", "Facet Row (Category)")
		output$facet_col_ui <- gen_var_ui("facet_col", "Facet Column (Category)")
		output$facet_wrap_ui <- gen_var_ui("facet_wrap", "Facet Wrap (Category) if selected, Facet Row and Column will be ignored")
		output$size_ui <- gen_var_ui("size_var", "Point Size")
		output$shape_ui <- gen_var_ui("shape_var", "Point Shape(Category)")

		output$hlines_ui <- gen_var_ui("hlines", "Horizontal Lines comma separated values 5, 7 (ignored if y-axis non-numeric)")
		output$hline_labels_ui <- gen_var_ui("hline_labels", "Horizontal Line Labels (optional) comma separated values Lower, Upper")
		output$vlines_ui <- gen_var_ui("vlines", "Vertical Lines comma separated values 3, 8 (ignored if x-axis non-numeric)")
		output$vline_labels_ui <- gen_var_ui("vline_labels", "Vertical Line Labels (optional) comma separated values Low, High")

		#output$x_scale <- gen_var_ui("x_scale", "X Axis Scale")
		#output$y_scale <- gen_var_ui("y_scale", "Y Axis Scale")
	  
		output$facet_scales_ui <- renderUI({
		  if (!(input$plot_type %in% c("pie")))
			selectInput("facet_scales", "Facet Scales", choices = c("none" = "fixed", "free_x", "free_y", "free_x_and_y" = "free"), selected = "fixed")
		})

		output$filter_column_selector <- renderUI({
		#selectizeInput("filter_columns", paste0("currently selected dataset: ", input$dataset, hr(), "Choose one or more variables (after clicking on the empty box below) to filter the currently selected dataset before using the filtered data for plotting. The selection of variable filters, if any, will be removed automatically whenever the dataset selected in the Plots tab changes"),
		#	choices = names(current_data()), multiple = TRUE)   
			selectizeInput(
			  "filter_columns",
			  label = HTML(paste0(
				"Currently selected dataset: <strong>", input$dataset, "</strong><br><br>",
				"Choose one or more variables (after clicking on the empty box below) to filter the dataset before plotting.<br><br>",
				"Any filter selection will be removed automatically if you change the dataset"
			  )),
			  choices = names(current_data()), 
			  multiple = TRUE
			)
		})

		output$filters_ui <- renderUI({
		  req(input$filter_columns)
		  bsky_temp_df <- current_data()

		  lapply(input$filter_columns, function(col) {
			inputId <- paste0("filter_", col)
			col_data <- bsky_temp_df[[col]]
			
			# if (inherits(col_data, c("numeric", "integer", "POSIXct", "Date"))) {
				# # Use sliderInput for date range
				# rng <- range(col_data, na.rm = TRUE)
			# }
				
			if (inherits(col_data, "POSIXct")) {
				rng <- range(col_data, na.rm = TRUE)
				sliderInput(inputId, col,
						  min = rng[1], max = rng[2], value = rng,
						  timeFormat = "%Y-%m-%d %H:%M:%S")
			} else if (inherits(col_data, "Date")) {
				rng <- range(col_data, na.rm = TRUE)
				sliderInput(inputId, col,
						  min = rng[1], max = rng[2], value = rng,
						  timeFormat = "%Y-%m-%d")
			}else if (is.numeric(col_data)) {
				rng <- range(col_data, na.rm = TRUE)
				sliderInput(inputId, col, min = rng[1], max = rng[2], value = rng)
			} else {
				checkboxGroupInput(inputId, col,
						 choices = sort(unique(col_data)),
						 selected = unique(col_data))
			}
		  })
		})


		observeEvent(input$reset_filters, {
			lapply(input$filter_columns, function(col) {
			  inputId <- paste0("filter_", col)
			  updateCheckboxGroupInput(session, inputId, selected = unique(current_data()[[col]]))
			})
		})

		filtered_data <- reactive({
			bsky_temp_df = NULL
			bsky_temp_df <- current_data()
			
			if(!("row_id" %in% names(bsky_temp_df))){
				bsky_temp_df$row_id <- 1:nrow(bsky_temp_df)
				# Reorder columns to make 'row_id' the first
				bsky_temp_df <- bsky_temp_df[, c("row_id", setdiff(names(bsky_temp_df), "row_id"))]
			}
			
			#df_names = names(bsky_temp_df)
			
			# if (!is.null(input$filter_columns)) {
			  # for (col in input$filter_columns) {
				# #bsky_temp_df[[col]] <- as.factor(bsky_temp_df[[col]])
				# inputId <- paste0("filter_", col)
				# val <- input[[inputId]]
				# if (!is.null(val)) {
				  # if (is.numeric(current_data()[[col]])) {
					# bsky_temp_df <- bsky_temp_df[bsky_temp_df[[col]] >= val[1] & bsky_temp_df[[col]] <= val[2], ]
				  # } else {
					# bsky_temp_df <- bsky_temp_df[bsky_temp_df[[col]] %in% val, ]
				  # }
				# }
			  # }
			# }
			
			if (!is.null(input$filter_columns)) {
			  for (col in input$filter_columns) {
				inputId <- paste0("filter_", col)
				val <- input[[inputId]]
				if (!is.null(val)) {
				  col_data <- current_data()[[col]]

				  if (inherits(col_data, c("Date", "POSIXct"))) {
					# Date or POSIXct: use range filter
					bsky_temp_df <- bsky_temp_df[bsky_temp_df[[col]] >= val[1] & bsky_temp_df[[col]] <= val[2], ]

				  } else if (is.numeric(col_data)) {
					# Numeric: use range filter
					bsky_temp_df <- bsky_temp_df[bsky_temp_df[[col]] >= val[1] & bsky_temp_df[[col]] <= val[2], ]

				  } else {
					# Character, Factor, or anything else: exact match filter
					bsky_temp_df <- bsky_temp_df[bsky_temp_df[[col]] %in% val, ]
				  }
				}
			  }
			}

			
			###########################################################################
			# All UI elements are defined, launched conditionally, and also reset based
			# vaious conditions like dataset or plot type selection changes
			###########################################################################
			
			###########################################################################
			# Actual ggplot() for plotting execution logic begins here 
			###########################################################################
			
			# Remove all dataset rows where NA is present in Grouping variable if selected
			# (not for pie charts: their X/Y inputs are hidden and may hold a leftover variable)
			if (input$x_var != "" && input$plot_type != "pie") {
			  bsky_temp_df <- bsky_temp_df[!is.na(bsky_temp_df[[input$x_var]]), , drop = FALSE]
			}
			
			if (input$y_var != "" && input$plot_type != "pie") {
			  bsky_temp_df <- bsky_temp_df[!is.na(bsky_temp_df[[input$y_var]]), , drop = FALSE]
			}
			
			if (input$group_var != "") {
			  bsky_temp_df <- bsky_temp_df[!is.na(bsky_temp_df[[input$group_var]]), , drop = FALSE]
			}
			
			# Remove all dataset rows where NA is present in if either row or column facet variable if selected
			if (input$facet_row != "") {
			  bsky_temp_df <- bsky_temp_df[!is.na(bsky_temp_df[[input$facet_row]]), , drop = FALSE]
			}
			if (input$facet_col != "") {
			  bsky_temp_df <- bsky_temp_df[!is.na(bsky_temp_df[[input$facet_col]]), , drop = FALSE]
			}
			
			if (input$plot_type %in% c("bar","box") && input$x_var != "") {  
			  bsky_temp_df[[input$x_var]] <- as.factor(bsky_temp_df[[input$x_var]])
			}
			
			if (input$group_var != "") {
			  bsky_temp_df[[input$group_var]] <- as.factor(bsky_temp_df[[input$group_var]])
			}
			
			if (input$shape_var != "") {
			  bsky_temp_df[[input$shape_var]] <- as.factor(bsky_temp_df[[input$shape_var]])
			}
			
			# The following as.data.frame() needed when a data frame has only one column
			#bsky_temp_df = as.data.frame(bsky_temp_df)
			#names(bsky_temp_df) = df_names
			
			bsky_temp_df
		})
  
	
		###############################################################################
		
		# Track selected row_ids
		selected_ids <- reactiveVal(integer(0))

		# Single click
		observeEvent(event_data("plotly_click"), {
			click <- event_data("plotly_click")
			req(click)

			if (!is.null(click) && !is.null(click$customdata)) {
				id <- click$customdata
				current <- selected_ids()
			
				 # Toggle selection
				if (id %in% current) {
				  selected_ids(setdiff(current, id))
				} else {
				  selected_ids(c(current, id))
				}
			}else {
				# Optionally reset selection or do nothing
				#selected_ids(NULL)
				selected_ids(selected_ids())
			}
		})
		
		# Rubber Band Selection(box/lasso) of multiple points with Toggle Logic
		observeEvent(event_data("plotly_selected"), {
		  sel <- event_data("plotly_selected")
		  req(sel)

		  if (!is.null(sel$customdata)) {
			ids <- sel$customdata
			current <- selected_ids()

			# Toggle logic: if id is already selected, deselect it
			new_selection <- current

			for (id in ids) {
			  if (id %in% current) {
				new_selection <- setdiff(new_selection, id)  # Deselect
			  } else {
				new_selection <- c(new_selection, id)        # Select
			  }
			}

			selected_ids(new_selection)
		  }
		})


		# output$click_table <- renderTable({
			# #clicked_points()
			# #selected_ids()
			# df <- filtered_data()
			# df[df$row_id %in% selected_ids(), ]
		# })
		
		output$click_table <- renderTable({
			df <- filtered_data()
			sel_rows <- df[df$row_id %in% selected_ids(), ]
			
			if (nrow(sel_rows) == 0) return(NULL)
			
			# Format both POSIXct and Date columns as character strings
			sel_rows[] <- lapply(sel_rows, function(col) {
				if (inherits(col, "POSIXct")) {
				  # Format each value based on whether it has a non-zero time
				  formatted <- ifelse(
					format(col, "%H:%M:%S") == "00:00:00",
					format(col, "%Y-%m-%d"),
					format(col, "%Y-%m-%d %H:%M:%S")
				  )
				  return(formatted)
				} else if (inherits(col, "Date")) {
				  return(format(col, "%Y-%m-%d"))
				} else {
				  return(col)
				}
			})

			sel_rows
		})
		
		output$clicked_rows_label <- renderText({
			df <- filtered_data()  # This is to create a reactive dependency to update the n 
			sel_rows <- df[df$row_id %in% selected_ids(), ]
			#n <- length(selected_ids())
			n = nrow(sel_rows)
			paste0("Dataset (", input$dataset, " ) Rows of the Clicked Points (", n, ") ")
		})


		observeEvent(input$clear_table, {
			#clicked_points(data.frame())
			selected_ids(integer(0))
		})
		
		observe({
			req(input$dataset, input$plot_type == "scatter")

			default_name <- paste0("clicked_data_", input$dataset)

			# Only update if the user hasn't manually changed it
			if (input$file_name == "_clicked_data" || grepl("^clicked_data_", input$file_name)) {
				updateTextInput(session, "file_name", value = default_name)
			}
		})

		observeEvent(input$save_table, {
			df <- filtered_data()
			sel_rows <- df[df$row_id %in% selected_ids(), ]

			if (nrow(sel_rows) == 0) {
				showNotification("No rows selected to save.", type = "warning")
				return()
			}

			# Check for empty file name
			if (is.null(input$file_name) || trimws(input$file_name) == "") {
				showNotification("File name cannot be empty.", type = "error")
				return()
			}

			# Get and check chosen directory
			dir <- chosen_dir()
			if (is.null(dir) || !nzchar(dir)) {
				showNotification("Please choose a directory (see under 'Download Options' tab) to save the file.", type = "error")
				return()
			}

			# Check for write permissions
			if (file.access(dir, 2) != 0) {
				showNotification(paste("No write permission for directory:", dir), type = "error")
				return()
			}

			# Construct full file path
			file_name <- paste0(input$file_name, ifelse(input$file_type == "rdata", ".RData", ".csv"))
			path <- file.path(dir, file_name)

			# Try saving file
			tryCatch({
				if (tolower(input$file_type) == "rdata") {
				  save(sel_rows, file = path)
				} else {
				  write.csv(sel_rows, file = path, row.names = FALSE)
				}
				showNotification(paste("File saved successfully to:", path), type = "message")
				}, error = function(e) {
				showNotification(paste("Error saving file:", e$message, " - Check whether the file", input$file_name, "is open or locked"), type = "error")
			})
		})
		
		observe({
		  valid_plot <- !is.null(current_plot_obj())
		  valid_dir <- !is.null(chosen_dir()) && nzchar(chosen_dir())

		  shinyjs::toggleState("download_plot", condition = valid_plot && valid_dir)
		})
		
		
		output$download_section <- renderUI({
		  # Check if directory is valid and button should be enabled
		  dir_valid <- !is.null(chosen_dir()) && nzchar(chosen_dir())

		  tags$div(
			style = "display: flex; align-items: center; gap: 10px;",

			if (dir_valid) {
			  # No tooltip if directory is valid
			  downloadButton("download_plot", "Download Plot")
			} else {
			  # Tooltip shown if button should be disabled
			  tags$div(
				title = "Select a directory under Download Options tab to enable the download button",
				downloadButton("download_plot", "Download Plot", disabled = TRUE)
			  )
			},

			selectInput(
			  inputId = "image_format",
			  label = "",
			  choices = c("PNG" = "png", "JPEG" = "jpeg", "SVG" = "svg", "TIFF" = "tiff", "PDF" = "pdf", "BMP" = "bmp", "EPS" = "eps"),  #"ps", "tex" (pictex) 
			  selected = "png",
			  width = "100px"
			)
		  )
		})


		output$download_plot <- downloadHandler(
			filename = function() {
				if (is.null(current_plot_obj())) {
					showNotification("No plot available to download.", type = "error")
					return(invisible(NULL))
				}
				# This specifies the default filename for the user's download
				ext <- input$image_format
				#paste0("Bsky_Graph_Builder_plot_", Sys.Date(), ".", ext) #format(Sys.time(), "%Y-%m-%d_%H-%M-%S")
				#paste0(input$plot_type,"_",input$dataset, "_", Sys.Date(), ".", input$image_format)
				paste0(input$plot_type,"_",input$dataset, "_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), ".", input$image_format)
			},
			content = function(file) {
				# Check if the plot is available
				if (is.null(current_plot_obj())) {
				  showNotification("No plot available to save. Please create a plot first.", type = "error")
					
					# Write dummy empty content to file to avoid error
					write("No plot available", file)

				  return()
				}
	
				# Get and check chosen directory
				dir <- chosen_dir()
				if (is.null(dir) || !nzchar(dir)) {
					showNotification("Please choose a directory (see under 'Download Options' tab) to save the plot", type = "error")
					
					# Write dummy empty content to file to avoid error
					write("No directory selected", file)
					
					return()
				}

				# Check for write permissions
				if (file.access(dir, 2) != 0) {
					showNotification(paste("No write permission for directory:", dir), type = "error")
					
					# Write dummy empty content to file to avoid error
					write("No write permission", file)
					
					return()
				}

				# Construct full file path
				#file_name <- paste0(input$file_name, ifelse(input$file_type == "rdata", ".RData", ".csv"))
				#path <- file.path(dir, file_name)

				# Construct the full file path for saving on the server
				#file_path <- file.path(dir, paste0(input$plot_type,"_",input$dataset, "_", Sys.Date(), ".", input$image_format))
				file_path <- file.path(dir, paste0(input$plot_type,"_",input$dataset, "_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), ".", input$image_format))

				# Try saving file
				tryCatch({
					# Save the plot to the specified directory on the server
					# Default width = 8, height = 6, units = "in", dpi = 300, scale = 1
					ggsave(file_path, plot = current_plot_obj(), 
										width = input$downloaded_plot_width, 
										height = input$downloaded_plot_height, 
										dpi = input$downloaded_plot_resolution, 
										units = input$downloaded_plot_height_width_units,
										scale = input$downloaded_plot_scale, 
										 bg     = ifelse(is.null(input$downloaded_plot_background_color) || input$downloaded_plot_background_color == "", 
												  "white", 
												  input$downloaded_plot_background_color),
										device = input$image_format)

					# Copy the saved file to the temporary file provided by downloadHandler
					file.copy(file_path, file, overwrite = TRUE)
				
					showNotification(paste("Plot saved successfully to:", file_path), type = "message")
					}, error = function(e) {
					showNotification(paste("Error saving Plot:", e$message, " - Check whether the file", file_path, "is open or locked"), type = "error")
					
					# Write fallback message to file to prevent browser error
					write(paste("Error:", e$message), file)
				})
			}
		)


	#########################################################
	# renderPlotly() is a Shiny server-side function that:
	# Takes R code that generates a Plotly object
	# Returns it as interactive output to be displayed in the 
	# UI using plotlyOutput
	# It’s the Plotly equivalent of renderPlot() (for base R plots) 
	# or renderPlot({ ggplot(...) }) (for ggplot2 plots).
	# observeEvent(list(input$dataset, input$plot_type), 
	##########################################################
	  #output$plot <- renderPlotly({
	  base_plot <- reactive({
		#bsky_temp_df_global = NULL
		
		#bsky_temp_df <- filtered_data()
		clicked_df <- clicked_points()

		#req(input$dataset,input$plot_type)
		#req(input$dataset, input$plot_type)
		
		#bsky_temp_df <- filtered_data()
		#plot_type <- input$plot_type
		
		#if (facet_resetting()) return(NULL)  # skip plotting during reset
		#req(!facet_resetting())
		
		#if (input$plot_type %in% c("scatter", "line", "histogram", "bar", "box","dot")) {
		# Line chart: X variable is optional. If left blank, y values are plotted in
		# dataset row order against row_id (assigned in filtered_data() before any filtering)
		line_x_by_row <- identical(input$plot_type, "line") && (is.null(input$x_var) || input$x_var == "")

		if (input$plot_type %in% c("scatter", "histogram", "bar","dot")) {
		  req(input$x_var)
		}
		if (input$plot_type %in% c("imr")) {
		  req(input$y_var)  # For IMR, y_var holds the measurement variable
		}
		if (input$plot_type %in% c("interval")) {
		  req(input$x_var, input$y_var)  # Interval needs both x (categorical) and y (numeric)
		}
		if (input$plot_type %in% c("scatter", "line", "box")) {
		  req(input$y_var)
		}
		if (input$plot_type %in% c("pie")) {
		  req(input$group_var)
		}
		
		bsky_temp_df <- filtered_data()
		plot_type <- input$plot_type

		p = NULL
		# Scatter only: category levels of an X/Y axis that was jittered as a categorical
		# axis (drawn at positions 1, 2, 3, ...). NULL when not applicable.
		scatter_x_cat_levels <- NULL
		scatter_y_cat_levels <- NULL
		
		
		if (input$plot_type %in% c("scatter", "line", "histogram","bar","box","dot")) {
			#aes_args <- list(x = as.name(ifelse(input$plot_type %in% c("box") && (is.null(input$x_var) || input$x_var == "") "", input$x_var)))
			aes_args <- list(
			  x = if (input$plot_type %in% c("box") && (is.null(input$x_var) || input$x_var == "")) {
				""
			  } else if (line_x_by_row) {
				as.name("row_id")
			  } else {
				as.name(input$x_var)
			  }
			)
			#if (input$y_var != "" && !(input$plot_type %in% c("histogram", "bar", "dot")) ) aes_args$y <- as.name(input$y_var)
			if (input$y_var != "" && !(input$plot_type %in% c("histogram", "dot")) ) aes_args$y <- as.name(input$y_var)
			if (input$group_var != "" && !(input$plot_type %in% c("dot"))) aes_args$color <- as.name(input$group_var)
			

			p <- ggplot(bsky_temp_df, do.call(aes, aes_args))
		}
		
		if(input$plot_type %in% c("histogram", "bar")){
			pos_type <- if (input$position == "dodge") "dodge" else "stack"
		}
		
		if (plot_type == "scatter") {
		  if (input$y_var != "") {
			bsky_temp_df$.clicked <- bsky_temp_df$row_id %in% selected_ids()

			# Build hover text
			bsky_temp_df$hover_text <- paste0(
			  "Row ID: ", bsky_temp_df$row_id, "<br>",
			  input$x_var, ": ", bsky_temp_df[[input$x_var]], "<br>",
			  input$y_var, ": ", bsky_temp_df[[input$y_var]]
			)

			# Protect against aesthetics using x/y vars
			base_vars_used <- c(input$x_var, input$y_var)
			size_var <- if (input$size_var %in% base_vars_used) "" else input$size_var
			shape_var <- if (input$shape_var %in% base_vars_used) "" else input$shape_var

			# Jitter logic
			show_jitter <- input$jitter %||% FALSE
			jitter_width <- input$jitter_spread_width %||% 0.2 
			
			if (show_jitter) {
			  set.seed(2469)
			  #bsky_temp_df$x_var_jit <- jitter(bsky_temp_df[[input$x_var]], amount = ifelse((class(bsky_temp_df[[input$x_var]]) %in% c("POSIXct","Date")), "(jitter_width*10)*60", jitter_width))
			  # Jitter rules by axis type:
			  #  - categorical (factor/character/logical) axis: points are spread within each
			  #    category's band (axis drawn at positions 1, 2, 3, ... labelled with the
			  #    category names); spread = slider value as a fraction of the gap between
			  #    categories, capped at 0.4 so points never spill into the next category
			  #  - numeric axis: jittered only when the other axis is numeric too; next to a
			  #    categorical axis it keeps its exact values. Spread is relative to that axis's
			  #    data range (slider x 10% of the range: 0.1 -> +-1%, 1 -> +-10%), so the slider
			  #    looks the same whatever the variable's scale or units
			  #  - slider at 0 means no jitter on any axis
			  #  - Date/time axis: never jittered
			  x_col_raw <- bsky_temp_df[[input$x_var]]
			  y_col_raw <- bsky_temp_df[[input$y_var]]
			  is_cat_axis <- function(v) is.factor(v) || is.character(v) || is.logical(v)
			  cat_axis_levels <- function(v) if (is.factor(v)) levels(droplevels(v)) else sort(unique(as.character(v[!is.na(v)])))
			  x_is_cat <- is_cat_axis(x_col_raw)
			  y_is_cat <- is_cat_axis(y_col_raw)
			  cat_spread <- min(jitter_width, 0.4)
			  num_jitter <- function(v) {
				span <- diff(range(v, na.rm = TRUE))
				if (!is.finite(span) || span == 0) span <- max(abs(v), 1, na.rm = TRUE)  # all values equal
				amt <- jitter_width * 0.1 * span
				# jitter() treats amount = 0 as 'use its default', so skip explicitly when the slider is 0
				if (amt > 0) jitter(v, amount = amt) else v
			  }
			  
			  if (x_is_cat) {
				scatter_x_cat_levels <- cat_axis_levels(x_col_raw)
				bsky_temp_df$x_var_jit <- match(as.character(x_col_raw), scatter_x_cat_levels) +
										  runif(nrow(bsky_temp_df), -cat_spread, cat_spread)
			  } else if (is.numeric(x_col_raw) && !y_is_cat) {
				bsky_temp_df$x_var_jit <- num_jitter(x_col_raw)
			  } else {
				bsky_temp_df$x_var_jit <- x_col_raw
			  }
			  
			  if (y_is_cat) {
				scatter_y_cat_levels <- cat_axis_levels(y_col_raw)
				bsky_temp_df$y_var_jit <- match(as.character(y_col_raw), scatter_y_cat_levels) +
										  runif(nrow(bsky_temp_df), -cat_spread, cat_spread)
			  } else if (is.numeric(y_col_raw) && !x_is_cat) {
				bsky_temp_df$y_var_jit <- num_jitter(y_col_raw)
			  } else {
				bsky_temp_df$y_var_jit <- y_col_raw
			  }
			} else {
			  bsky_temp_df$x_var_jit <- bsky_temp_df[[input$x_var]]
			  bsky_temp_df$y_var_jit <- bsky_temp_df[[input$y_var]]
			}

			# Set up color mapping if group_var is selected
			if (input$group_var != "") {
			  group_levels <- unique(bsky_temp_df[[input$group_var]])
			  group_colors <- setNames(scales::hue_pal()(length(group_levels)), group_levels)
			  bsky_temp_df$color <- group_colors[as.character(bsky_temp_df[[input$group_var]])]

			  # Add group to hover
			  bsky_temp_df$hover_text <- paste0(
				bsky_temp_df$hover_text, "<br>Group: ", bsky_temp_df[[input$group_var]]
			  )
			} else {
			  bsky_temp_df$color <- "black"  # default color
			}

			# === Build the ggplot ===
			# Base ggplot
			p <- ggplot(bsky_temp_df, aes(
			  x = x_var_jit,
			  y = y_var_jit,
			  customdata = row_id,
			  text = hover_text
			))
			
			# Add manual legend if group_var is selected
			if (input$group_var != "") {
			
			########################################################################################################
			# The following does not work to keep the top or bottom mosts within plotly canvas when legends are added
			
				# # Dynamically handle POSIXct on x and/or y axes
				# x_dummy <- if (inherits(bsky_temp_df[[input$x_var]], "POSIXct")) as.POSIXct(NA) else NA
				# y_dummy <- if (inherits(bsky_temp_df[[input$y_var]], "POSIXct")) as.POSIXct(NA) else NA

				# legend_df <- data.frame(
					# x = x_dummy,
					# y = y_dummy,
					# group = factor(names(group_colors), levels = names(group_colors))
				# )

			  # # Add manual legend with invisible geom_point
			  # p <- p +
				# geom_point(
				  # data = legend_df,
				  # aes(x = x, y = y, color = group),
				  # inherit.aes = FALSE,
				  # show.legend = TRUE
				# ) +
				# scale_color_manual(
				  # name = input$group_var,
				  # values = group_colors
				# ) +
				# guides(color = guide_legend(override.aes = list(size = 4)))
			########################################################################################################
			
				#y_range <- range(bsky_temp_df$y_var_jit, na.rm = TRUE)
				#y_pad <- 0.05 * diff(y_range)

				#p <- p + scale_y_continuous(
				#  name = bsky_temp_df$y_var_jit,
				#  limits = c(y_range[1] - y_pad, y_range[2] + y_pad)
				#)
				
				###########################
				# Smart dummy coordinates with invisble points for group color legends to work
				##########################
				
				# Position of the invisible legend points: median for numeric and Date/time
				# axes (as before); for categorical (factor/character) axes use the first
				# observed value, since median() fails on those ("need numeric data")
				legend_anchor <- function(v) {
				  if (is.numeric(v) || inherits(v, c("Date", "POSIXct"))) median(v, na.rm = TRUE) else v[!is.na(v)][1]
				}
				x_mid <- legend_anchor(bsky_temp_df$x_var_jit)
				y_mid <- legend_anchor(bsky_temp_df$y_var_jit)

				legend_df <- data.frame(
				  x = rep(x_mid, length(group_colors)),
				  y = rep(y_mid, length(group_colors)),
				  group = factor(names(group_colors), levels = names(group_colors))
				)

				# Transparent legend points
				p <- p +
				  geom_point(
					data = legend_df,
					aes(x = x, y = y, color = group),
					inherit.aes = FALSE,
					show.legend = TRUE,
					alpha = 0 # make the dummy points invisible on the plot
				  ) +
				  scale_color_manual(
					name = input$group_var,
					values = group_colors
				  ) +
				  guides(color = guide_legend(override.aes = list(size = 4, alpha = 1)))
			}

			# === Main point layer with conditional aesthetics ===
			point_aes <- aes()
			if (size_var != "") point_aes <- modifyList(point_aes, aes(size = .data[[size_var]]))
			if (shape_var != "") point_aes <- modifyList(point_aes, aes(shape = .data[[shape_var]]))

			p <- p + geom_point(mapping = point_aes, color = bsky_temp_df$color) #size = 3, alpha = 0.7

			# === Overlay: clicked points with shape 22 ===
			p <- p + geom_point(
			  data = bsky_temp_df[bsky_temp_df$.clicked, ],
			  aes(
				x = x_var_jit,
				y = y_var_jit,
				customdata = row_id,
				text = hover_text
			  ),
			  shape = 22, size = 3, stroke = 0.5, color = "black", fill = NA, inherit.aes = FALSE
			)

			# === Smooth layer (optional) ===
			# (skipped when a categorical axis was jittered: the fit would use category positions)
			if (input$scatter_smooth != "" && is.null(scatter_x_cat_levels) && is.null(scatter_y_cat_levels)) {
			  se_val <- input$std_error_band %||% FALSE
			  conf_int_val <- input$smooth_confInt %||% 0.95

			  if (input$group_var != "") {
				if (input$scatter_smooth == "loess") {
				  p <- p + geom_smooth(
				    #aes(x = x_var_jit, y = y_var_jit, color = bsky_temp_df$color),
					aes(x = x_var_jit, y = y_var_jit, color = .data[[input$group_var]]),
					method = "loess", se = se_val, level = conf_int_val, span = input$loess_span, #color = bsky_temp_df$color, 
					alpha = 0.3, #group = input$group_var
					show.legend = FALSE,
					inherit.aes = FALSE
				  )
				} else {
				  p <- p + geom_smooth(
				    aes(x = x_var_jit, y = y_var_jit, color = .data[[input$group_var]]), #color = .data[[input$group_var]] color = bsky_temp_df$color
					method = input$scatter_smooth, se = se_val, level = conf_int_val, #color = bsky_temp_df$color,
					alpha = 0.3,  #group = input$group_var
					show.legend = FALSE,
					inherit.aes = FALSE
				  )
				}
			  } else {
				if (input$scatter_smooth == "loess") {
				  p <- p + geom_smooth(
					aes(x = x_var_jit, y = y_var_jit),
					method = "loess", se = se_val, level = conf_int_val, span = input$loess_span,
					alpha = 0.3, color = "#727272", inherit.aes = FALSE
				  )
				} else {
				  # p <- p + geom_smooth(
					# method = input$scatter_smooth, se = se_val, level = conf_int_val,
					# alpha = 0.3, color = "#727272"
				  # )
				  p <- p + geom_smooth(
					  aes(x = x_var_jit, y = y_var_jit),
					  method = input$scatter_smooth, se = se_val, level = conf_int_val,
					  alpha = 0.3, color = "#727272", inherit.aes = FALSE
					)
				}
			  }
			}
			
			p <- p + labs(x = input$x_var, y = input$y_var)
			
			# Jittered categorical axes are drawn at positions 1, 2, 3, ...: show the category names
			if (!is.null(scatter_x_cat_levels)) {
			  p <- p + scale_x_continuous(breaks = seq_along(scatter_x_cat_levels), labels = scatter_x_cat_levels, minor_breaks = NULL)
			}
			if (!is.null(scatter_y_cat_levels)) {
			  p <- p + scale_y_continuous(breaks = seq_along(scatter_y_cat_levels), labels = scatter_y_cat_levels, minor_breaks = NULL)
			}
			
		   }
		   
		  } else  if (plot_type == "box") {
		  if (input$y_var != "") {
			change_outlier_points_red <- input$change_outlier_red %||% FALSE
			
			show_jitter <- input$jitter %||% FALSE 
			jitter_spread_width_val <- input$jitter_spread_width %||% 0.2

			# Identify outliers
			if (is.null(input$x_var) || input$x_var == "") {
				bsky_x_var = "" #NULL
				plot_df <- bsky_temp_df %>%
				  dplyr::filter(!is.na(.data[[input$y_var]])) %>%
				  dplyr::mutate(
					q1 = quantile(.data[[input$y_var]], 0.25, na.rm = TRUE),
					q3 = quantile(.data[[input$y_var]], 0.75, na.rm = TRUE),
					iqr = q3 - q1,
					lower = q1 - 1.5 * iqr,
					upper = q3 + 1.5 * iqr,
					is_outlier = (.data[[input$y_var]] < lower) | (.data[[input$y_var]] > upper)
				  ) %>%
				  dplyr::ungroup()
			}else{
				bsky_x_var = input$x_var
				plot_df <- bsky_temp_df %>%
				  dplyr::filter(!is.na(.data[[input$x_var]]), !is.na(.data[[input$y_var]])) %>%
				  dplyr::group_by(across(all_of(input$x_var))) %>%
				  dplyr::mutate(
					q1 = quantile(.data[[input$y_var]], 0.25, na.rm = TRUE),
					q3 = quantile(.data[[input$y_var]], 0.75, na.rm = TRUE),
					iqr = q3 - q1,
					lower = q1 - 1.5 * iqr,
					upper = q3 + 1.5 * iqr,
					is_outlier = (.data[[input$y_var]] < lower) | (.data[[input$y_var]] > upper)
				  ) %>%
				  dplyr::ungroup()
			}

			# Split into main + outliers
			outlier_df <- plot_df %>% dplyr::filter(is_outlier)
			non_outlier_df <- plot_df %>% dplyr::filter(!is_outlier)

			# Base plot with boxplot
			if (input$group_var != "") {
			  p <- p + geom_boxplot(
				na.rm = TRUE,
				aes_string(fill = input$group_var)
			  )
			} else {
			  p <- p + geom_boxplot(na.rm = TRUE)
			}

			# Add red outliers manually
			if (change_outlier_points_red && nrow(outlier_df) > 0) {
			  p <- p + geom_point(
				data = outlier_df,
				#aes_string(x = input$x_var, y = input$y_var),
				aes_string(x = ifelse(bsky_x_var == '',1,bsky_x_var), y = input$y_var),
				color = "red",
				size = 2,
				inherit.aes = FALSE
			  )
			}

			if(show_jitter){
				set.seed(2469) # fixed the seed so that jitter point pointsition is not randomized by ggplot()
				# Jitter non-outlier points only
				if (input$group_var != "") {
				  p <- p + geom_jitter(
					data = non_outlier_df,
					width = jitter_spread_width_val, 
					alpha = 0.5,
					#aes_string(x = input$x_var, y = input$y_var, color = input$group_var),
					aes_string(x = ifelse(bsky_x_var == '',1,bsky_x_var), y = input$y_var, color = input$group_var),
					inherit.aes = FALSE
				  )
				} else {
				  p <- p + geom_jitter(
					data = non_outlier_df,
					width = jitter_spread_width_val, 
					alpha = 0.5,
					#aes_string(x = input$x_var, y = input$y_var),
					aes_string(x = ifelse(bsky_x_var == '',1,bsky_x_var), y = input$y_var),
					inherit.aes = FALSE
				  )
				}
			}
			
			if(input$plot_engine != "plotly"){
				p = p + stat_summary(
						fun.data = function(y) {
						data.frame(
						y = c(median(y), quantile(y, probs = 0.25), quantile(y, probs = 0.75)),
						label = c(
						paste(round(median(y), 2)),
						paste(round(quantile(y, probs = 0.25), 2)),
						paste(round(quantile(y, probs = 0.75), 2))
						)
						)
						},
						geom = "text",
						#aes(label = ..label..), 
						# aes(label = after_stat(label), y = after_stat(y)),  # map both y and label
						aes(label = after_stat(label)),
						position = position_dodge(width = 0.2), #0.75
						hjust = -0.5,
						vjust = -0.5,
						color = "black",
						size = 4
					)
			}
		  }
		  
		} else if (plot_type == "histogram") {
		  if (input$group_var != "") {
			p <- p + geom_histogram(na.rm = TRUE, bins = 9, aes_string(fill = input$group_var), 
									alpha = 0.7, position = pos_type)
		  } else {
			p <- p + geom_histogram(na.rm = TRUE, bins = 9, fill = "#87CEEB", alpha = 0.7) ##87CEEB "#06b7db" #ADD8E6
		  }

		} else if (plot_type == "line") {
		  #req(input$y_var)
		  if (input$y_var != ""){
			  # Default TRUE until the checkbox exists (avoids relying on %||%)
			  show_line_points <- is.null(input$line_show_points) || isTRUE(input$line_show_points)

			  if (input$group_var != "") {
				# Line and points take the group colour from the base aes (color = group_var)
				p <- p + geom_line(na.rm = TRUE, aes_string(group = input$group_var), linewidth = 0.8)
				if (show_line_points) {
				  p <- p + geom_point(na.rm = TRUE, size = 1.5)
				}
			  } else {
				# Grey connecting line with black points on each observation
				p <- p + geom_line(na.rm = TRUE, aes(group = 1), color = "grey45", linewidth = 0.8)
				if (show_line_points) {
				  p <- p + geom_point(na.rm = TRUE, size = 1.5, color = "black")
				}
			  }

			  # No X variable: x axis is the row id in dataset order
			  # (a user-supplied X-axis label from Themes & Options still overrides this)
			  if (line_x_by_row) {
				p <- p + scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
						 labs(x = "ID")
			  }
		  }

		} else if (plot_type == "bar") {
		  # if (input$group_var != "") {
			# p <- p + geom_bar(na.rm = TRUE, aes_string(fill = input$group_var), position = pos_type)
		  # } else {
			# p <- p + geom_bar(na.rm = TRUE, fill = "#06b7db")
		  # }
		  
		  if (!is.null(input$y_var) && input$y_var != "") {
			# Case 1: x + y (+ group optional) → geom_col
			if (input$group_var != "") {
			  p <- p + geom_col(
				aes_string(fill = input$group_var),
				position = pos_type,
				na.rm = TRUE
			  )
			} else {
			  p <- p + geom_col(
				fill = "#87CEEB", #"#06b7db"
				position = pos_type,
				na.rm = TRUE
			  )
			}
		  } else {
			# Case 2: x only (+ group optional) → geom_bar (counts)
			if (input$group_var != "") {
			  p <- p + geom_bar(
				aes_string(fill = input$group_var),
				position = pos_type,
				na.rm = TRUE
			  )
			} else {
			  p <- p + geom_bar(
				fill = "#87CEEB", #"#06b7db"
				position = pos_type,
				na.rm = TRUE
			  )
			}
		  }

		}else if (plot_type == "dot") { #dot_plot_point_size dot_plot_stack_up_ratio
			  #req(input$x_var)
			  #stackratio_spread_points = ifelse(input$stackratio != '', as.numeric(input$stackratio), 4) 
			  #jitter_width <- input$jitter_spread_width %||% 0.2 stackratio
			  #stackratio_spread_points = input$stackratio %||% 4  
			  stackratio_spread_points = 6
			  
			  #showNotification(paste("Stack Ratio Slider Value1:", stackratio_spread_points), type = "message")
			  #showNotification(paste("Stack Ratio Slider Value2:", input$stackratio), type = "message")
			  
			  if(input$group_var != ""){
				p <- p + geom_dotplot(aes_string(fill = input$group_var), method = "histodot", binwidth = 0.1, stackdir = "up", dotsize =input$dot_plot_point_size, binaxis = "x", stackratio = input$dot_plot_stack_up_ratio, color = NA)
			 } else {
				p <- p + geom_dotplot(method = "histodot", binwidth = 0.1, stackdir = "up", dotsize = input$dot_plot_point_size, binaxis = "x", stackratio = input$dot_plot_stack_up_ratio)
			  }
			  
			  p <- p +
			  scale_x_continuous(breaks = pretty(bsky_temp_df[[input$x_var]], n = 10), labels = scales::number_format()) +  # More x ticks
			  scale_y_continuous(NULL, breaks = NULL) +  # Removes y-axis title and ticks
			  theme(
				axis.text.y = element_blank(),           # Removes y-axis labels
				axis.ticks.y = element_blank()           # Removes tick marks
			  )
		} else if(plot_type == "pie") { #pie chart does not get rendered by ggploty(). Hence fall back to plotly() directly
			#req(input$dataset)
			#req(input$group_var)
			
			#bsky_temp_df <- get(input$dataset)
			bsky_temp_df <- filtered_data()
			
			# pie_df <- bsky_temp_df %>%
			  # dplyr::count(!!sym(input$group_var)) %>%
			  # dplyr::mutate(!!input$group_var := as.factor(!!sym(input$group_var)))
			  
			pie_df <- bsky_temp_df %>%
			  dplyr::count(!!sym(input$group_var)) %>%
			  dplyr::mutate(
				!!input$group_var := as.factor(!!sym(input$group_var)),
				perc = n / sum(n) * 100,
				label = paste0(n, " (", round(perc, 1), "%)")
			  )
			  
			p = ggplot(pie_df, aes(x = "", y = n, fill = !!sym(input$group_var))) +
					geom_col(width = 1, color = "white") +
					coord_polar(theta = "y") +
					geom_text(aes(label = label), position = position_stack(vjust = 0.5), size = 4) +
					theme_void() +   # remove axes and background
					theme(legend.title = element_blank()) #+
					#labs(title = paste("Pie Chart of", input$group_var))
					
			p <- p + ggtitle(paste("Pie Chart of", input$group_var))+
							theme(plot.title = element_text(hjust = 0.5)) #hjust = 0 → left, 0.5 → center, 1 → right
		}

		########################################################################
		# IM-R Chart (Individuals & Moving Range) - dual panel SPC chart
		# Requires: y_var = measurement variable; x_var (optional) = index/label
		# Supports: group_var (phase/group coloring), hlines (extra ref lines),
		#           facet_row/col/wrap, themes, axis angles, title/labels,
		#           plotly (interactive) and ggplot (static) canvas modes
		########################################################################
		else if (plot_type == "imr") {
		  req(input$y_var)
		  
		  imr_df   <- bsky_temp_df
		  meas_var <- input$y_var
		  
		  # Determine x-axis (index/label): use x_var if provided, else row order
		  if (!is.null(input$x_var) && input$x_var != "") {
			imr_df$.imr_x <- imr_df[[input$x_var]]
		  } else {
			imr_df$.imr_x <- seq_len(nrow(imr_df))
		  }
		  
		  # Detect x-axis type using current_data() — the original unmodified dataset,
		  # same pattern as scatter plot. This avoids dplyr-corrupted class detection.
		  imr_x_is_datetime <- !is.null(input$x_var) && input$x_var != "" &&
								inherits(current_data()[[input$x_var]], c("POSIXct", "POSIXt"))
		  imr_x_is_date     <- !is.null(input$x_var) && input$x_var != "" &&
								inherits(current_data()[[input$x_var]], "Date")
		  imr_x_is_numeric  <- if (!is.null(input$x_var) && input$x_var != "") {
								  is.numeric(current_data()[[input$x_var]])
								} else TRUE  # seq_len is numeric
		  
		  # Control limit sigma multiplier
		  n_sigma <- if (!is.null(input$imr_sigma_method) && input$imr_sigma_method == "custom") {
			input$imr_num_sigmas %||% 3
		  } else {
			3
		  }
		  d2 <- 1.128   # unbiasing constant for MR of n=2
		  D4 <- 3.267   # upper control chart constant for MR of n=2
		  
		  # Determine the active facet variable (wrap takes precedence over row/col)
		  facet_var <- if (!is.null(input$facet_wrap) && input$facet_wrap != "") {
			input$facet_wrap
		  } else if (!is.null(input$facet_row) && input$facet_row != "") {
			input$facet_row
		  } else if (!is.null(input$facet_col) && input$facet_col != "") {
			input$facet_col
		  } else {
			NULL
		  }
		  
		  # When both row and col are set, use a combined interaction variable
		  # so limits are computed per unique row×col combination
		  if (!is.null(input$facet_row) && input$facet_row != "" &&
			  !is.null(input$facet_col) && input$facet_col != "") {
			imr_df$.facet_combined <- interaction(imr_df[[input$facet_row]],
												  imr_df[[input$facet_col]], sep = " | ")
			facet_var <- ".facet_combined"
		  }
		  
		  has_facet <- !is.null(facet_var)
		  
		  # -----------------------------------------------------------------------
		  # Compute I and MR, then CL/UCL/LCL per facet group (or globally).
		  # MR resets at facet boundaries so the first obs of each facet gets NA MR.
		  # -----------------------------------------------------------------------
		  if (has_facet) {
			imr_df$.facet_grp <- as.factor(imr_df[[facet_var]])
			
			imr_df <- imr_df %>%
			  dplyr::group_by(.facet_grp) %>%
			  dplyr::mutate(
				.I  = .data[[meas_var]],
				.MR = c(NA, abs(diff(.data[[meas_var]])))
			  ) %>%
			  dplyr::ungroup() %>%
			  as.data.frame()
			
			# Per-facet limit table — one row per facet level
			facet_limits <- imr_df %>%
			  dplyr::group_by(.facet_grp) %>%
			  dplyr::summarise(
				.I_bar  = mean(.I,  na.rm = TRUE),
				.MR_bar = mean(.MR, na.rm = TRUE),
				.n      = sum(!is.na(.I)),
				.I_UCL  = mean(.I, na.rm = TRUE) + n_sigma * (mean(.MR, na.rm = TRUE) / d2),
				.I_LCL  = mean(.I, na.rm = TRUE) - n_sigma * (mean(.MR, na.rm = TRUE) / d2),
				.MR_UCL = D4 * mean(.MR, na.rm = TRUE),
				.MR_LCL = 0,
				.groups = "drop"
			  )
			
			# Merge per-facet limits back so each row knows its own limits
			imr_df <- dplyr::left_join(imr_df, facet_limits, by = ".facet_grp")
			
			# Convert back to plain data.frame
			imr_df <- as.data.frame(imr_df)
			
			# Restore .imr_x from bsky_temp_df (filtered_data() result) which
			# preserves the original POSIXct/Date class unlike dplyr-processed copies.
			# left_join preserves left-side row order so indices align correctly.
			if (!is.null(input$x_var) && input$x_var != "") {
			  imr_df$.imr_x <- bsky_temp_df[[input$x_var]][
				match(imr_df$row_id, bsky_temp_df$row_id)]
			}
			
			imr_df$.I_ooc  <- !is.na(imr_df$.I)  & (imr_df$.I  > imr_df$.I_UCL | imr_df$.I  < imr_df$.I_LCL)
			imr_df$.MR_ooc <- !is.na(imr_df$.MR) & (imr_df$.MR > imr_df$.MR_UCL)
			
			# Also store in the row-level columns expected by the panel builder
			imr_df$.I_bar  <- imr_df$.I_bar
			imr_df$.MR_bar <- imr_df$.MR_bar
			
			# Summary for titles
			total_n      <- sum(facet_limits$.n)
			total_ooc_I  <- sum(imr_df$.I_ooc,  na.rm = TRUE)
			total_ooc_MR <- sum(imr_df$.MR_ooc, na.rm = TRUE)
			# Representative global values for the overall title
			I_bar  <- weighted.mean(facet_limits$.I_bar,  facet_limits$.n)
			MR_bar <- weighted.mean(facet_limits$.MR_bar, facet_limits$.n)
			I_UCL  <- mean(facet_limits$.I_UCL)
			I_LCL  <- mean(facet_limits$.I_LCL)
			MR_UCL <- mean(facet_limits$.MR_UCL)
			MR_LCL <- 0
			
		  } else {
			# Global — no faceting
			imr_df$.I   <- imr_df[[meas_var]]
			imr_df$.MR  <- c(NA, abs(diff(imr_df[[meas_var]])))
			
			I_bar  <- mean(imr_df$.I,  na.rm = TRUE)
			MR_bar <- mean(imr_df$.MR, na.rm = TRUE)
			I_UCL  <- I_bar  + n_sigma * (MR_bar / d2)
			I_LCL  <- I_bar  - n_sigma * (MR_bar / d2)
			MR_UCL <- D4 * MR_bar
			MR_LCL <- 0
			
			imr_df$.I_UCL  <- I_UCL;  imr_df$.I_LCL  <- I_LCL;  imr_df$.I_bar  <- I_bar
			imr_df$.MR_UCL <- MR_UCL; imr_df$.MR_LCL <- MR_LCL; imr_df$.MR_bar <- MR_bar
			
			imr_df$.I_ooc  <- !is.na(imr_df$.I)  & (imr_df$.I  > I_UCL | imr_df$.I  < I_LCL)
			imr_df$.MR_ooc <- !is.na(imr_df$.MR) & (imr_df$.MR > MR_UCL)
			
			# Ensure plain data.frame (bsky_temp_df may be a tibble)
			imr_df <- as.data.frame(imr_df)
			
			# Restore .imr_x from bsky_temp_df to preserve POSIXct/Date class
			if (!is.null(input$x_var) && input$x_var != "") {
			  imr_df$.imr_x <- bsky_temp_df[[input$x_var]]
			}
			
			total_n      <- sum(!is.na(imr_df$.I))
			total_ooc_I  <- sum(imr_df$.I_ooc,  na.rm = TRUE)
			total_ooc_MR <- sum(imr_df$.MR_ooc, na.rm = TRUE)
		  }
		  
		  # Hover text (uses per-row limit columns — correct for both faceted and global)
		  imr_df$.hover_I <- paste0(
			if (!is.null(input$x_var) && input$x_var != "") paste0(input$x_var, ": ", imr_df$.imr_x, "<br>") else paste0("Obs: ", imr_df$.imr_x, "<br>"),
			meas_var, ": ", round(imr_df$.I, 4), "<br>",
			"CL: ", round(imr_df$.I_bar, 4), " | UCL: ", round(imr_df$.I_UCL, 4), " | LCL: ", round(imr_df$.I_LCL, 4),
			ifelse(imr_df$.I_ooc, "<br><b>OUT OF CONTROL</b>", "")
		  )
		  imr_df$.hover_MR <- paste0(
			if (!is.null(input$x_var) && input$x_var != "") paste0(input$x_var, ": ", imr_df$.imr_x, "<br>") else paste0("Obs: ", imr_df$.imr_x, "<br>"),
			"MR: ", round(imr_df$.MR, 4), "<br>",
			"CL: ", round(imr_df$.MR_bar, 4), " | UCL: ", round(imr_df$.MR_UCL, 4), " | LCL: 0",
			ifelse(imr_df$.MR_ooc, "<br><b>OUT OF CONTROL</b>", "")
		  )
		  
		  # When faceted + datetime/date x-axis: convert .imr_x to numeric
		  # (seconds since epoch for POSIXct, days since epoch for Date).
		  # This avoids ggplot's automatic ScaleContinuousDatetime which calls
		  # transform_time() on facet-sliced data and errors when the class
		  # has been stripped by dplyr. We use scale_x_continuous with a
		  # custom label formatter to restore human-readable axis labels.
		  imr_x_fmt <- NULL  # label formatter for numeric-converted datetime axis
		  if (has_facet && (imr_x_is_datetime || imr_x_is_date)) {
			if (imr_x_is_datetime) {
			  orig_tzone <- attr(bsky_temp_df[[input$x_var]], "tzone") %||% "UTC"
			  imr_df$.imr_x  <- as.numeric(imr_df$.imr_x)
			  imr_x_fmt <- function(x) format(as.POSIXct(x, origin = "1970-01-01",
														   tz = orig_tzone),
											   "%b %d\n%H:%M")
			} else {
			  imr_df$.imr_x  <- as.numeric(imr_df$.imr_x)
			  imr_x_fmt <- function(x) format(as.Date(x, origin = "1970-01-01"), "%b %d")
			}
			# Also convert in imr_df_mr (built below from imr_df)
		  }
		  imr_x_max <- if (imr_x_is_datetime || imr_x_is_date) {
			max(imr_df$.imr_x, na.rm = TRUE)
		  } else if (imr_x_is_numeric) {
			max(imr_df$.imr_x, na.rm = TRUE)
		  } else {
			nrow(imr_df)
		  }

		  # -----------------------------------------------------------------------
		  # Helper: build one SPC sub-chart panel.
		  # When faceted, uses geom_hline(data=limits_df, aes(yintercept=...)) mapped
		  # to the facet variable so ggplot routes each limit to the correct panel.
		  # When not faceted, falls back to global geom_hline + annotate().
		  # -----------------------------------------------------------------------
		  build_imr_panel <- function(df, y_col, hover_col, ooc_col,
									  ucl_col, cl_col, lcl_col,
									  y_label, chart_title,
									  limits_df = NULL) {
			
			p_sub <- ggplot(df, aes(x = .imr_x, y = .data[[y_col]], text = .data[[hover_col]])) +
			  # Connecting line — black; group by facet var to avoid cross-panel lines
			  geom_line(aes(group = if (has_facet && !is.null(facet_var)) .data[[facet_var]] else 1),
						color = "black", linewidth = 0.6, na.rm = TRUE) +
			  # All regular points — black filled circles
			  geom_point(color = "black", size = 2, na.rm = TRUE) +
			  # Out-of-control points — red filled circles drawn on top
			  geom_point(
				data = df[df[[ooc_col]] & !is.na(df[[ooc_col]]), ],
				aes(x = .imr_x, y = .data[[y_col]]),
				color = "red", fill = "red", size = 3.5, shape = 21,
				inherit.aes = FALSE, na.rm = TRUE
			  )
			
			if (has_facet && !is.null(limits_df)) {
			  # Per-facet reference lines via data — ggplot maps each row to its panel
			  p_sub <- p_sub +
				geom_hline(data = limits_df,
						   aes(yintercept = .data[[cl_col]]),
						   linetype = "solid", color = "green4", linewidth = 0.8) +
				geom_hline(data = limits_df,
						   aes(yintercept = .data[[ucl_col]]),
						   linetype = "solid", color = "red", linewidth = 0.8) +
				geom_hline(data = limits_df,
						   aes(yintercept = .data[[lcl_col]]),
						   linetype = "solid", color = "red", linewidth = 0.8) +
				# Per-facet limit labels via geom_text mapped to facet variable
				geom_text(data = limits_df,
						  aes(x = Inf, y = .data[[ucl_col]],
							  label = paste0("UCL\n", round(.data[[ucl_col]], 3))),
						  hjust = 1.1, vjust = 0.5, size = 2.8,
						  color = "red",   inherit.aes = FALSE) +
				geom_text(data = limits_df,
						  aes(x = Inf, y = .data[[cl_col]],
							  label = paste0("CL\n",  round(.data[[cl_col]],  3))),
						  hjust = 1.1, vjust = 0.5, size = 2.8,
						  color = "green4", inherit.aes = FALSE) +
				geom_text(data = limits_df,
						  aes(x = Inf, y = .data[[lcl_col]],
							  label = paste0("LCL\n", round(.data[[lcl_col]], 3))),
						  hjust = 1.1, vjust = 0.5, size = 2.8,
						  color = "red",   inherit.aes = FALSE)
			} else {
			  # Global reference lines + right-edge annotations
			  cl_val  <- df[[cl_col]][1]
			  ucl_val <- df[[ucl_col]][1]
			  lcl_val <- df[[lcl_col]][1]
			  p_sub <- p_sub +
				geom_hline(yintercept = cl_val,  linetype = "solid", color = "green4", linewidth = 0.8) +
				geom_hline(yintercept = ucl_val, linetype = "solid", color = "red",    linewidth = 0.8) +
				geom_hline(yintercept = lcl_val, linetype = "solid", color = "red",    linewidth = 0.8) +
				annotate("text", x = imr_x_max, y = ucl_val,
						 label = paste0("UCL\n", round(ucl_val, 2)),
						 hjust = -0.05, vjust = 0.5, size = 3.0, color = "red") +
				annotate("text", x = imr_x_max, y = cl_val,
						 label = paste0("CL\n",  round(cl_val,  2)),
						 hjust = -0.05, vjust = 0.5, size = 3.0, color = "green4") +
				annotate("text", x = imr_x_max, y = lcl_val,
						 label = paste0("LCL\n", round(lcl_val, 2)),
						 hjust = -0.05, vjust = 0.5, size = 3.0, color = "red")
			}
			
			# X-axis scale: only add explicit scale when NOT faceted.
			# When faceted + POSIXct, letting ggplot auto-detect avoids
			# transform_time() errors caused by dplyr stripping POSIXct class
			# during facet panel data slicing.
			if (!has_facet) {
			  if (imr_x_is_datetime) {
				p_sub <- p_sub + scale_x_datetime(
				  breaks = scales::pretty_breaks(n = 8),
				  expand = expansion(mult = c(0.02, 0.18)))
			  } else if (imr_x_is_date) {
				p_sub <- p_sub + scale_x_date(
				  breaks = scales::pretty_breaks(n = 8),
				  expand = expansion(mult = c(0.02, 0.18)))
			  } else if (imr_x_is_numeric) {
				p_sub <- p_sub + scale_x_continuous(
				  breaks = scales::pretty_breaks(n = 8),
				  expand = expansion(mult = c(0.02, 0.18)))
			  } else {
				p_sub <- p_sub + scale_x_discrete(
				  expand = expansion(add = c(0.5, 3)))
			  }
			} else {
			  # Faceted datetime/date: .imr_x was converted to numeric above;
			  # use scale_x_continuous with a label formatter for readability.
			  # Numeric/discrete types get their normal scales.
			  if ((imr_x_is_datetime || imr_x_is_date) && !is.null(imr_x_fmt)) {
				p_sub <- p_sub + scale_x_continuous(
				  breaks = scales::pretty_breaks(n = 6),
				  labels = imr_x_fmt,
				  expand = expansion(mult = c(0.02, 0.05)))
			  } else if (imr_x_is_numeric) {
				p_sub <- p_sub + scale_x_continuous(
				  breaks = scales::pretty_breaks(n = 8),
				  expand = expansion(mult = c(0.02, 0.05)))
			  } else {
				p_sub <- p_sub + scale_x_discrete(
				  expand = expansion(add = c(0.5, 1)))
			  }
			}
			
			p_sub <- p_sub +
			  labs(
				x     = if (!is.null(input$x_var) && input$x_var != "") input$x_var else "Observation",
				y     = y_label,
				title = chart_title
			  ) +
			  theme(plot.title = element_text(hjust = 0.5, face = "bold"))
			
			# Apply facets if active
			if (has_facet) {
			  if (!is.null(input$facet_wrap) && input$facet_wrap != "") {
				p_sub <- p_sub + facet_wrap(input$facet_wrap, scales = input$facet_scales %||% "fixed")
			  } else {
				row_f <- ifelse(is.null(input$facet_row) || input$facet_row == "", ".", input$facet_row)
				col_f <- ifelse(is.null(input$facet_col) || input$facet_col == "", ".", input$facet_col)
				p_sub <- p_sub + facet_grid(as.formula(paste(row_f, "~", col_f)),
											scales = input$facet_scales %||% "fixed")
			  }
			}
			
			p_sub
		  }
		  
		  # Build limits_df for faceted mode (rename columns for the panel builder)
		  imr_limits_I  <- NULL
		  imr_limits_MR <- NULL
		  if (has_facet) {
			imr_limits_I <- facet_limits %>%
			  dplyr::rename(
				!!facet_var := .facet_grp   # rename back to original facet var name for ggplot mapping
			  ) %>%
			  dplyr::select(all_of(facet_var), .I_bar, .I_UCL, .I_LCL)
			
			imr_limits_MR <- facet_limits %>%
			  dplyr::rename(!!facet_var := .facet_grp) %>%
			  dplyr::select(all_of(facet_var), .MR_bar, .MR_UCL, .MR_LCL)
			
			# Rename .facet_grp in df too so facet_wrap/facet_grid can find the column
			imr_df$.facet_grp <- NULL  # remove helper column; original column still present
		  }
		  
		  # Build I and MR sub-charts
		  imr_df_mr <- imr_df[!is.na(imr_df$.MR), ]  # drop first obs of each group (NA MR)
		  
		  i_title_suffix  <- if (has_facet) "" else
			paste0("  |  n=", total_n,
				   "  CL=", round(I_bar, 3), "  UCL=", round(I_UCL, 3), "  LCL=", round(I_LCL, 3))
		  mr_title_suffix <- if (has_facet) "" else
			paste0("  |  CL=", round(MR_bar, 3), "  UCL=", round(MR_UCL, 3), "  LCL=0")
		  
		  i_title <- paste0("Individuals (I) Chart", i_title_suffix,
							if (total_ooc_I  > 0) paste0("  [OOC pts: ", total_ooc_I,  "]") else "")
		  mr_title <- paste0("Moving Range (MR) Chart", mr_title_suffix,
							 if (total_ooc_MR > 0) paste0("  [OOC pts: ", total_ooc_MR, "]") else "")
		  
		  p_I  <- build_imr_panel(imr_df,    ".I",  ".hover_I",  ".I_ooc",
								  ".I_UCL",  ".I_bar",  ".I_LCL",  meas_var,  i_title,
								  limits_df = imr_limits_I)
		  p_MR <- build_imr_panel(imr_df_mr, ".MR", ".hover_MR", ".MR_ooc",
								  ".MR_UCL", ".MR_bar", ".MR_LCL", "Moving Range", mr_title,
								  limits_df = imr_limits_MR)
		  
		  # Extra horizontal reference lines + labels from the hlines UI (I chart only)
		  if (current_hlines() != "") {
			parse_coords_local <- function(s) suppressWarnings(as.numeric(unlist(strsplit(s, ","))))
			parse_labels_local <- function(s) {
			  if (is.null(s) || !nzchar(trimws(s))) return(character(0))
			  trimws(unlist(strsplit(s, ",")))
			}
			extra_y      <- parse_coords_local(current_hlines())
			extra_labels <- parse_labels_local(current_hline_labels())
			extra_y      <- extra_y[!is.na(extra_y)]
			
			if (length(extra_y) > 0) {
			  # Pad labels vector to match lines; missing entries become ""
			  if (length(extra_labels) == 0) {
				extra_labels <- rep("", length(extra_y))
			  } else if (length(extra_labels) < length(extra_y)) {
				extra_labels <- c(extra_labels, rep("", length(extra_y) - length(extra_labels)))
			  } else {
				extra_labels <- extra_labels[seq_along(extra_y)]
			  }
			  
			  for (k in seq_along(extra_y)) {
				# Always draw the reference line
				p_I <- p_I +
				  geom_hline(yintercept = extra_y[k], linetype = "dotted",
							 color = "blue", linewidth = 0.7)
				# Always annotate the value; prepend the user label if one was provided
				lbl <- trimws(extra_labels[k])
				annotation_text <- if (!is.na(lbl) && nzchar(lbl)) {
				  paste0(lbl, "\n", extra_y[k])
				} else {
				  paste0(" \n", extra_y[k])
				}
				p_I <- p_I +
				  annotate("text",
						   x     = imr_x_max,
						   y     = extra_y[k],
						   label = annotation_text,
						   hjust = -0.05, vjust = 0.5,
						   size  = 3.0, color = "blue")
			  }
			}
		  }
		  
		  # Apply themes, axis angles, legend position
		  apply_imr_theme <- function(pp) {
			if (!is.null(input$plot_theme) && input$plot_theme != "default") {
			  theme_str <- input$plot_theme
			  if (theme_str == "solarized_light") {
				pp <- pp + ggthemes::theme_solarized(light = TRUE)
			  } else if (theme_str == "solarized_dark") {
				pp <- pp + ggthemes::theme_solarized(light = FALSE)
			  } else {
				parts <- strsplit(theme_str, "::")[[1]]
				theme_func <- getFromNamespace(parts[2], ns = parts[1])
				pp <- pp + theme_func()
			  }
			}
			# For datetime/date x-axis default to 45° so labels don't overlap;
			# user can override via the x-angle slider in Themes & Options
			user_x_angle <- input$x_angle %||% 0
			effective_x_angle <- if ((imr_x_is_datetime || imr_x_is_date) && user_x_angle == 0) 45 else user_x_angle
			y_angle <- input$y_angle %||% 0
			pp <- pp + theme(
			  axis.text.x = element_text(angle = effective_x_angle, vjust = 1, hjust = 1),
			  axis.text.y = element_text(angle = y_angle, vjust = 1, hjust = 1),
			  legend.position = input$legends_pos,
			  legend.text  = element_text(size = 12),
			  legend.title = element_text(size = 13, face = "bold")
			)
			pp
		  }
		  p_I  <- apply_imr_theme(p_I)
		  p_MR <- apply_imr_theme(p_MR)
		  
		  # Optional overall plot title (overrides sub-titles if supplied)
		  if (!is.null(input$plot_title) && input$plot_title != "") {
			p_I <- p_I + ggtitle(paste0(input$plot_title, " — Individuals (I)")) +
			  theme(plot.title = element_text(hjust = 0.5))
			p_MR <- p_MR + ggtitle(paste0(input$plot_title, " — Moving Range (MR)")) +
			  theme(plot.title = element_text(hjust = 0.5))
		  }
		  if (!is.null(input$x_axis_label) && input$x_axis_label != "") {
			p_I  <- p_I  + xlab(input$x_axis_label)
			p_MR <- p_MR + xlab(input$x_axis_label)
		  }
		  if (!is.null(input$y_axis_label) && input$y_axis_label != "") {
			p_I  <- p_I  + ylab(input$y_axis_label)
		  }
		  
		  # Store both sub-charts as a list (handled in renderPlot / renderPlotly below)
		  p <- list(I = p_I, MR = p_MR, type = "imr",
					has_facet    = has_facet,
					facet_limits = if (has_facet) facet_limits else NULL,
					facet_var    = if (has_facet) facet_var    else NULL,
					stats = list(
					  n       = total_n,
					  I_bar   = I_bar,   I_UCL  = I_UCL,   I_LCL  = I_LCL,
					  MR_bar  = MR_bar,  MR_UCL = MR_UCL,  n_sigma = n_sigma,
					  ooc_I   = total_ooc_I,
					  ooc_MR  = total_ooc_MR
					))
		  
		  # current_plot_obj stores only the I-chart ggplot for ggsave compatibility
		  observe({ current_plot_obj(p_I) })
		  return(p)
		}
		
		########################################################################
		# Interval Plot (Mean & Confidence Intervals)
		# Requires: x_var = categorical grouping, y_var = numeric response
		# Supports: group_var (color), facet_row/col/wrap, hlines,
		#           themes, axis angles, title/labels, CI level slider,
		#           plotly (interactive) and ggplot (static) canvas modes
		########################################################################
		else if (plot_type == "interval") {
		  req(input$x_var, input$y_var)
		  
		  iv_df    <- bsky_temp_df
		  x_var    <- input$x_var
		  y_var    <- input$y_var
		  grp_var  <- if (!is.null(input$group_var) && input$group_var != "") input$group_var else NULL
		  ci_level <- input$interval_ci %||% 0.95
		  
		  # Ensure x is treated as a factor for categorical grouping
		  iv_df[[x_var]] <- as.factor(iv_df[[x_var]])
		  
		  # -----------------------------------------------------------------------
		  # Detect active facet variable(s) — must be included in group_by so that
		  # means and CIs are computed separately for each facet panel.
		  # When both facet_row and facet_col are set, both are included.
		  # -----------------------------------------------------------------------
		  facet_vars <- c()
		  if (!is.null(input$facet_wrap) && input$facet_wrap != "") {
			facet_vars <- input$facet_wrap
		  } else {
			if (!is.null(input$facet_row) && input$facet_row != "") facet_vars <- c(facet_vars, input$facet_row)
			if (!is.null(input$facet_col) && input$facet_col != "") facet_vars <- c(facet_vars, input$facet_col)
		  }
		  has_facet <- length(facet_vars) > 0
		  
		  # -----------------------------------------------------------------------
		  # Per-group summary: mean, CI lower, CI upper
		  # Grouping includes: x_var + optional group_var + all active facet vars
		  # This ensures each facet panel gets its own statistically correct limits
		  # -----------------------------------------------------------------------
		  grp_cols <- unique(c(x_var, grp_var, facet_vars))
		  
		  iv_summary <- iv_df %>%
			dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols))) %>%
			dplyr::summarise(
			  .mean  = mean(.data[[y_var]], na.rm = TRUE),
			  .n     = sum(!is.na(.data[[y_var]])),
			  .sd    = sd(.data[[y_var]], na.rm = TRUE),
			  .ci    = ifelse(
				sum(!is.na(.data[[y_var]])) > 1,
				qt(1 - (1 - ci_level) / 2, df = sum(!is.na(.data[[y_var]])) - 1) *
				  sd(.data[[y_var]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[y_var]]))),
				0
			  ),
			  .groups = "drop"
			) %>%
			dplyr::mutate(
			  .lower = .mean - .ci,
			  .upper = .mean + .ci
			) %>%
			as.data.frame()
		  
		  # Join summary back to main df so facets and hover text work correctly
		  iv_df <- dplyr::left_join(iv_df, iv_summary, by = grp_cols) %>% as.data.frame()
		  
		  # Hover text for plotly
		  iv_df$.hover <- paste0(
			x_var, ": ", iv_df[[x_var]], "<br>",
			if (!is.null(grp_var)) paste0(grp_var, ": ", iv_df[[grp_var]], "<br>") else "",
			if (has_facet) paste0(paste(facet_vars, collapse = "/"), ": ",
								  apply(iv_df[, facet_vars, drop = FALSE], 1,
										paste, collapse = "/"), "<br>") else "",
			"Mean: ", round(iv_df$.mean, 4), "<br>",
			"CI ", round(ci_level * 100, 1), "%: [",
			round(iv_df$.lower, 4), ", ", round(iv_df$.upper, 4), "]", "<br>",
			"n: ", iv_df$.n
		  )
		  
		  # -----------------------------------------------------------------------
		  # Build the ggplot
		  # -----------------------------------------------------------------------
		  if (!is.null(grp_var)) {
			p <- ggplot(iv_df, aes(x = .data[[x_var]], y = .data[[y_var]],
								   color = .data[[grp_var]], text = .hover))
		  } else {
			p <- ggplot(iv_df, aes(x = .data[[x_var]], y = .data[[y_var]],
								   text = .hover))
		  }
		  
		  # Raw data points — shown only when jitter checkbox is ticked
		  show_jitter_iv <- input$jitter %||% TRUE
		  jitter_w_iv    <- input$jitter_spread_width %||% 0.1
		  
		  if (show_jitter_iv) {
			if (!is.null(grp_var)) {
			  # When grouped, inherit color from global aes so points match group color
			  p <- p + geom_point(alpha = 0.4,
								  position = position_jitter(width = jitter_w_iv, seed = 42),
								  size = 1.5, na.rm = TRUE)
			} else {
			  # No grouping — fixed grey
			  p <- p + geom_point(alpha = 0.4,
								  color = "#838386",
								  position = position_jitter(width = jitter_w_iv, seed = 42),
								  size = 1.5, na.rm = TRUE)
			}
		  }
		  
		  # Error bars (CI) — one per x level (+ group if present)
		  if (!is.null(grp_var)) {
			p <- p +
			  geom_errorbar(data = iv_summary,
							aes(x = .data[[x_var]],
								ymin = .lower, ymax = .upper,
								color = .data[[grp_var]]),
							width = 0.2, linewidth = 0.8,
							inherit.aes = FALSE) +
			  geom_point(data = iv_summary,
						 aes(x = .data[[x_var]], y = .mean,
							 color = .data[[grp_var]]),
						 size = 3, inherit.aes = FALSE)
		  } else {
			p <- p +
			  geom_errorbar(data = iv_summary,
							aes(x = .data[[x_var]], ymin = .lower, ymax = .upper),
							color = "#050505", width = 0.2, linewidth = 0.8,
							inherit.aes = FALSE) +
			  geom_point(data = iv_summary,
						 aes(x = .data[[x_var]], y = .mean),
						 color = "#050505", size = 3,
						 inherit.aes = FALSE)
		  }
		  
		  # Labels use position_nudge for y-offset — ggplotly honours nudge correctly
		  # unlike hjust/vjust. Font size 4 and hjust=-0.1 matches the reference image style.
		  y_range   <- diff(range(iv_df[[y_var]], na.rm = TRUE))
		  y_nudge_u <- y_range * 0.04   # above upper whisker
		  y_nudge_l <- -y_range * 0.04  # below lower whisker
		  
		  p <- p +
			# Upper CI label — nudged above the upper whisker
			geom_text(data = iv_summary,
					  aes(x = .data[[x_var]], y = .upper,
						  label = round(.upper, 2)),
					  color = "blue", size = 4,
					  fontface = "bold",
					  position = position_nudge(y = y_nudge_u),
					  hjust = -0.1, inherit.aes = FALSE) +
			# Mean label — nudged below the mean point
			geom_text(data = iv_summary,
					  aes(x = .data[[x_var]], y = .mean,
						  label = round(.mean, 2)),
					  color = "black", size = 4,
					  fontface = "bold",
					  position = position_nudge(y = -y_nudge_u),
					  hjust = -0.1, inherit.aes = FALSE) +
			# Lower CI label — nudged below the lower whisker
			geom_text(data = iv_summary,
					  aes(x = .data[[x_var]], y = .lower,
						  label = round(.lower, 2)),
					  color = "blue", size = 4,
					  fontface = "bold",
					  position = position_nudge(y = y_nudge_l),
					  hjust = -0.1, inherit.aes = FALSE)
		  
		  # Horizontal reference lines (from hlines UI)
		  # Use same annotation pattern as IMR chart: x = last category position
		  # with hjust=-0.05 — this works correctly in both ggplot and plotly canvas.
		  if (current_hlines() != "") {
			parse_hlines <- function(s) suppressWarnings(as.numeric(unlist(strsplit(s, ","))))
			parse_hlabels <- function(s) {
			  if (is.null(s) || !nzchar(trimws(s))) return(character(0))
			  trimws(unlist(strsplit(s, ",")))
			}
			hy      <- parse_hlines(current_hlines())
			hlabels <- parse_hlabels(current_hline_labels())
			hy      <- hy[!is.na(hy)]
			if (length(hlabels) == 0)          hlabels <- rep("", length(hy))
			if (length(hlabels) < length(hy))  hlabels <- c(hlabels, rep("", length(hy) - length(hlabels)))
			hlabels <- hlabels[seq_along(hy)]
			
			# Last x category level — equivalent to imr_x_max for continuous axes
			x_levels_iv <- levels(as.factor(iv_df[[x_var]]))
			x_last_iv   <- x_levels_iv[length(x_levels_iv)]
			
			for (k in seq_along(hy)) {
			  p <- p + geom_hline(yintercept = hy[k], linetype = "dashed",
								  color = "darkred", linewidth = 0.6)
			  lbl <- trimws(hlabels[k])
			  annotation_text <- if (!is.na(lbl) && nzchar(lbl)) {
				paste0(lbl, "\n", hy[k])
			  } else {
				paste0(" \n", hy[k])
			  }
			  p <- p + annotate("text",
								x     = x_last_iv,
								y     = hy[k],
								label = annotation_text,
								hjust = -0.05, vjust = 0.5,
								size  = 3.2, color = "darkred")
			}
		  }
		  
		  # Facets
		  if (!is.null(input$facet_wrap) && input$facet_wrap != "") {
			p <- p + facet_wrap(input$facet_wrap, scales = input$facet_scales %||% "fixed")
		  } else if ((!is.null(input$facet_row) && input$facet_row != "") ||
					 (!is.null(input$facet_col) && input$facet_col != "")) {
			row_f <- ifelse(is.null(input$facet_row) || input$facet_row == "", ".", input$facet_row)
			col_f <- ifelse(is.null(input$facet_col) || input$facet_col == "", ".", input$facet_col)
			p <- p + facet_grid(as.formula(paste(row_f, "~", col_f)),
								scales = input$facet_scales %||% "fixed")
		  }
		  
		  # Axis angle, legend, labels
		  x_angle <- input$x_angle %||% 0
		  y_angle <- input$y_angle %||% 0
		  p <- p + theme(
			axis.text.x  = element_text(angle = x_angle, vjust = 1, hjust = 1),
			axis.text.y  = element_text(angle = y_angle, vjust = 1, hjust = 1),
			legend.position = input$legends_pos,
			legend.text  = element_text(size = 12),
			legend.title = element_text(size = 13, face = "bold")
		  )
		  
		  # Y-axis breaks
		  p <- p + scale_y_continuous(breaks = scales::pretty_breaks(n = 10))
		  
		  # Labs
		  plot_title_str <- if (!is.null(input$plot_title) && input$plot_title != "") {
			input$plot_title
		  } else {
			paste0(y_var, " by ", x_var,
				   " - Interval Plot (Mean & ", round(ci_level * 100, 1), "% CI)")
		  }
		  p <- p + labs(
			title = plot_title_str,
			x     = if (!is.null(input$x_axis_label) && input$x_axis_label != "") input$x_axis_label else x_var,
			y     = if (!is.null(input$y_axis_label) && input$y_axis_label != "") input$y_axis_label else y_var,
			color = if (!is.null(grp_var)) grp_var else NULL
		  ) + theme(plot.title = element_text(hjust = 0.5))
		  
		  # Apply theme from Themes & Options tab (same pattern as scatter)
		  if (!is.null(input$plot_theme) && input$plot_theme != "default") {
			theme_str <- input$plot_theme
			if (theme_str == "solarized_light") {
			  p <- p + ggthemes::theme_solarized(light = TRUE)
			} else if (theme_str == "solarized_dark") {
			  p <- p + ggthemes::theme_solarized(light = FALSE)
			} else {
			  parts <- strsplit(theme_str, "::")[[1]]
			  theme_func <- getFromNamespace(parts[2], ns = parts[1])
			  p <- p + theme_func()
			}
		  }
		  
		  current_plot_obj(p)
		  # Cache summary + metadata for plotly label rendering
		  iv_summary_cache(list(
			summary  = iv_summary,
			x_var    = x_var,
			grp_var  = grp_var,
			grp_cols = grp_cols
		  ))
		  return(p)
		}
		#Plotly ingores legend.position completely
		#####################################################################################
		
		#if (input$group_var != "" && input$legends_pos !="right") {
		#	p = p + theme(legend.position = input$legends_pos)
		#}
		
		p = p + theme(
		  legend.position = input$legends_pos,
		  legend.text = element_text(size = 12),
		  legend.title = element_text(size = 13, face = "bold"),
		  legend.key.width = unit(1.5, "cm"),
		  legend.key.height = unit(0.6, "cm")
		)
		
		# if (input$legends_pos %in% c("top", "bottom")) {
		  # p = p + theme(
			# legend.box = "horizontal"
		  # )
		# }
		
		# p = p + theme(
		  # legend.box.margin = margin(5, 5, 5, 5),
		  # legend.box.spacing = unit(0.5, "cm")
		# )

		#######################################################################
		# Facet variable management if specified. if specified Facet Wrap takes 
		# precedence and Facet row and column will be ignored
		#######################################################################
		
		if (input$facet_wrap != "") {
		  p <- p + facet_wrap(input$facet_wrap, scales = input$facet_scales)
		}else if (input$facet_row != "" || input$facet_col != "") {
		  row_facet <- ifelse(input$facet_row == "", ".", input$facet_row)
		  col_facet <- ifelse(input$facet_col == "", ".", input$facet_col)
		  facet_formula <- as.formula(paste(row_facet, "~", col_facet))
		  p <- p + facet_grid(facet_formula, scales = input$facet_scales)
		} 

		##########################################################################
		# Plot reference lines and line labels if any, skip/ignore reference lines 
		# for axis with time, factor, and character variables
		##########################################################################
		
		parse_coords <- function(input_str) {
		  suppressWarnings(as.numeric(unlist(strsplit(input_str, ","))))
		}

		parse_labels <- function(input_str) {
		  trimws(unlist(strsplit(input_str, ",")))
		}

		hlines <- reactive({
		  coords <- parse_coords(current_hlines()) #parse_coords(input$hlines)
		  if (length(coords) == 0 || all(is.na(coords))) {
			return(NULL)  # or return(data.frame(y = numeric(0), label = character(0)))
		  }

		  #coords = sort(coords)
		  labels <- parse_labels(current_hline_labels()) #parse_labels(input$hline_labels)
		  if(length(labels) > length(coords)) labels = labels[1:length(coords)]
		  data.frame(
			y = coords,
			label = if(length(labels) == 0){
				c(rep("",length(coords)))
			}else if (length(labels) < length(coords)) {
			  c(labels, coords[(length(labels) + 1):length(coords)])
			} else {
			  labels
			},
			stringsAsFactors = FALSE
		  )
		})

		vlines <- reactive({
		  coords <- parse_coords(current_vlines()) #parse_coords(input$vlines)
		  if (length(coords) == 0 || all(is.na(coords))) {
			return(NULL)  # or return(data.frame(x = numeric(0), label = character(0)))
		  }

		  #coords = sort(coords)
		  labels <- parse_labels(current_vline_labels())
		  if(length(labels) > length(coords)) labels = labels[1:length(coords)]
		  data.frame(
			x = coords,
			label = if(length(labels) == 0){
				c(rep("",length(coords)))
			}else if (length(labels) < length(coords)) {
			  c(labels, coords[(length(labels) + 1):length(coords)])
			} else {
			  labels
			},
			stringsAsFactors = FALSE
		  )
		})


		#plot_data <- current_data() 
		plot_data = bsky_temp_df

		if(current_hlines() != "" || current_vlines() != "")
		{
			#if (!is.null(input$x_var) && input$x_var !='' && !is.null(input$y_var) && input$y_var !='' &&((!is.null(hlines()) && nrow(hlines()) > 0))||(!is.null(vlines()) && nrow(vlines()) > 0)) {
			if (((!is.null(hlines()) && nrow(hlines()) > 0))||(!is.null(vlines()) && nrow(vlines()) > 0)) {
				x_range <- NULL
				y_range <- NULL

				# Check if x_var is numeric
				if (!is.null(input$x_var) && input$x_var !=''){
					is_x_numeric <- !inherits(current_data()[[input$x_var]], c("Date", "POSIXct", "factor", "character"))
				}else{
					is_x_numeric = TRUE
				}

				# Check if y_var is numeric
				if(!is.null(input$y_var) && input$y_var !=''){
					is_y_numeric <- !inherits(current_data()[[input$y_var]], c("Date", "POSIXct", "factor", "character"))
				}else{
					is_y_numeric = TRUE
				}

				# Calculate x_range and y_range for numeric variables
				if (is_x_numeric) {
					if (!is.null(input$x_var) && input$x_var !=''){
						x_range <- range(plot_data[[input$x_var]], na.rm = TRUE)
					}else if (line_x_by_row){
						# Line chart without X variable: x axis is row_id
						x_range <- range(plot_data$row_id, na.rm = TRUE)
					}else{
						#x_range = c(1,1)
						x_range = NULL
					}
				}
				if (is_y_numeric) {
					if(!is.null(input$y_var) && input$y_var !=''){
						y_range <- range(plot_data[[input$y_var]], na.rm = TRUE)
					}else{
						#y_range = c(0, max(hlines()$y, na.rm = TRUE)) #sum(!is.na(plot_data[[input$x_var]])))
						#y_range = c(0, Inf)
						y_range = NULL
					}
				}

				# Handle horizontal lines if y is numeric
				if (is_y_numeric && !is.null(hlines()) && nrow(hlines()) > 0) {
					x_val <- if (!is.null(scatter_x_cat_levels)) {
								  length(scatter_x_cat_levels)  # jittered categorical x: last category position
								} else if (!is.null(x_range)) {
								  x_range[2]
								} else {
								  x_data <- plot_data[[input$x_var]]
								  
								  if (inherits(x_data, "POSIXct") || inherits(x_data, "Date")) {
									max(x_data, na.rm = TRUE)
								  } else if (is.factor(x_data) || is.character(x_data)) {
									# Use the last level / value as fallback
									levels_or_unique <- if (is.factor(x_data)) levels(x_data) else unique(x_data)
									levels_or_unique[length(levels_or_unique)]
								  } else {
									Inf
								  }
								}
					
					y_coords <- hlines()$y
					if(!is.null(y_range)){
						y_range[2] <- max(y_range[2], max(y_coords, na.rm = TRUE))
					}
						
					for (i in seq_len(nrow(hlines()))) {
					  p <- p + 
						geom_hline(yintercept = y_coords[i], linetype = "dashed", color = "red") +
						annotate("text", 
								 #x = if (!is.null(x_range)) x_range[2] else Inf,
								 x = x_val,
								 y = y_coords[i], 
								 label = paste(y_coords[i], "\n", hlines()$label[i]), 
								 hjust = -0.1, vjust = -0.5)
					}
				}

				# Handle vertical lines if x is numeric
				if (is_x_numeric && !is.null(vlines()) && nrow(vlines()) > 0) {
					y_val <- if (!is.null(scatter_y_cat_levels)) {
								  length(scatter_y_cat_levels)  # jittered categorical y: last category position
								} else if (!is.null(y_range)) {
								  y_range[2]
								} else {
								  y_data <- plot_data[[input$y_var]]
								  
								  if (inherits(y_data, "POSIXct") || inherits(y_data, "Date")) {
									max(y_data, na.rm = TRUE)
								  } else if (is.factor(y_data) || is.character(y_data)) {
									# Use the last level / value as fallback
									levels_or_unique <- if (is.factor(y_data)) levels(y_data) else unique(y_data)
									levels_or_unique[length(levels_or_unique)]
								  } else {
									Inf
								  }
								}
						
					x_coords <- vlines()$x
					if(!is.null(x_range)){
						x_range[2] <- max(x_range[2], max(x_coords, na.rm = TRUE))
					}

					for (i in seq_len(nrow(vlines()))) {
					  p <- p + 
						geom_vline(xintercept = x_coords[i], linetype = "dashed", color = "red") +
						annotate("text", 
								 x = x_coords[i], 
								 #y = if (!is.null(y_range)) y_range[2] else Inf,
								 y = y_val,
								 label = paste(x_coords[i], "\n", vlines()$label[i]), 
								 hjust = -0.3, vjust = 0.8)
					}
				}

				# Apply extended axis limits (accomodates if hline or vline coordinate values exceed 
				# the original xlimit and ylimit of the original plot x and y axis data
				if (!is.null(x_range) && !is.null(y_range)) {
				p <- p + coord_cartesian(xlim = x_range, ylim = y_range)
				} else if (!is.null(x_range)) {
				p <- p + coord_cartesian(xlim = x_range)
				} else if (!is.null(y_range)) {
				p <- p + coord_cartesian(ylim = y_range)
				}
			}
		}

		# Axis scales (log / continuous / date) apply to x-y plots only. A pie chart has no
		# X/Y axes, and its hidden X/Y inputs can still hold a variable from an earlier plot
		# (e.g. a numeric X from a scatter), which would add a numeric X scale and break the pie.
		if (!identical(plot_type, "pie")) {
			#################################################################################
			# Change to log scale log10, log2, or the natural log. The default is continuous.
			# The log transform will fail if there is zero or negative in the data
			#################################################################################
			if (input$x_scale != "continuous" && input$x_var != "" && is.numeric(bsky_temp_df[[input$x_var]])) {
			  p <- p + switch(input$x_scale,
				"log10" = scale_x_continuous(trans = log10_trans(), breaks = scales::pretty_breaks(n = 10)),
												#breaks = trans_breaks("log10", function(x) 10^x),
												#labels = trans_format("log10", math_format(10^.x))),
				"log2" = scale_x_continuous(trans = log2_trans(), breaks = scales::pretty_breaks(n = 10)),
												#breaks = trans_breaks("log2", function(x) 2^x),
												#labels = trans_format("log2", math_format(2^.x))),
				"log" = scale_x_continuous(trans = log_trans(), breaks = scales::pretty_breaks(n = 10)) #,
												#breaks = trans_breaks("log", function(x) exp(x)),
												#labels = trans_format("log", math_format(e^.x)))
				)
			}
			if (input$y_scale != "continuous" && input$y_var != "" && is.numeric(bsky_temp_df[[input$y_var]])) {
			  p <- p + switch(input$y_scale,
			   "log10" = scale_y_continuous(trans = log10_trans(), breaks = scales::pretty_breaks(n = 10)),
												#breaks = trans_breaks("log10", function(x) 10^x),
												#labels = trans_format("log10", math_format(10^.x))),
				"log2" = scale_y_continuous(trans = log2_trans(), breaks = scales::pretty_breaks(n = 10)),
												#breaks = trans_breaks("log2", function(x) 2^x),
												#labels = trans_format("log2", math_format(2^.x))),
				"log" = scale_y_continuous(trans = log_trans(), breaks = scales::pretty_breaks(n = 10)) #,
												#breaks = trans_breaks("log", function(x) exp(x)),
												#labels = trans_format("log", math_format(e^.x)))
			  )
			}
		
			if (input$x_scale == "continuous" && input$x_var != "" && is.numeric(bsky_temp_df[[input$x_var]])) {
				p <- p + scale_x_continuous(breaks = scales::pretty_breaks(n = 10))
			}
		
			# if (inherits(current_data()[[input$x_var]], "Date")) {
			  # p <- p + scale_x_date(date_labels = input$axis_date_format, breaks = scales::pretty_breaks(n = 10))
			# } else if (inherits(current_data()[[input$x_var]], "POSIXct")) {
			  # p <- p + scale_x_datetime(date_labels = paste(input$axis_date_format, input$axis_time_format), breaks = scales::pretty_breaks(n = 10))
			# }
		
			if (inherits(current_data()[[input$x_var]], "Date")) {
			  if (nzchar(input$axis_date_format)) {
				p <- p + scale_x_date(
				  date_labels = input$axis_date_format,
				  breaks = scales::pretty_breaks(n = 10)
				)
			  } else {
				p <- p + scale_x_date(
				  breaks = scales::pretty_breaks(n = 10)
				)
			  }
			} else if (inherits(current_data()[[input$x_var]], "POSIXct")) {
			  if (nzchar(input$axis_date_format) || nzchar(input$axis_time_format)) {
				combined_format <- trimws(paste(input$axis_date_format, input$axis_time_format))
				p <- p + scale_x_datetime(
				  date_labels = combined_format,
				  breaks = scales::pretty_breaks(n = 10)
				)
			  } else {
				p <- p + scale_x_datetime(
				  breaks = scales::pretty_breaks(n = 10)
				)
			  }
			}

		
			if (input$y_scale == "continuous" && input$y_var != "" && is.numeric(bsky_temp_df[[input$y_var]])) {
				p <- p + scale_y_continuous(breaks = scales::pretty_breaks(n = 10))
			}
		
			# if (inherits(current_data()[[input$y_var]], "Date")) {
			  # p <- p + scale_y_date(breaks = scales::pretty_breaks(n = 10))
			# } else if (inherits(current_data()[[input$y_var]], "POSIXct")) {
			  # p <- p + scale_y_datetime(breaks = scales::pretty_breaks(n = 10))
			# }
		
			if (inherits(current_data()[[input$y_var]], "Date")) {
			  if (nzchar(input$axis_date_format)) {
				p <- p + scale_y_date(
				  date_labels = input$axis_date_format,
				  breaks = scales::pretty_breaks(n = 10)
				)
			  } else {
				p <- p + scale_y_date(
				  breaks = scales::pretty_breaks(n = 10)
				)
			  }
			} else if (inherits(current_data()[[input$y_var]], "POSIXct")) {
			  if (nzchar(input$axis_date_format) || nzchar(input$axis_time_format)) {
				combined_format <- trimws(paste(input$axis_date_format, input$axis_time_format))
				p <- p + scale_y_datetime(
				  date_labels = combined_format,
				  breaks = scales::pretty_breaks(n = 10)
				)
			  } else {
				p <- p + scale_y_datetime(
				  breaks = scales::pretty_breaks(n = 10)
				)
			  }
			}
		}
		

		if (input$plot_type %in% c("scatter", "line", "histogram","bar","box", "dot", "pie")){
			if(!is.null(p)){
				# Apply themes 
				
				# selected_theme <- input$plot_theme
				# if (selected_theme == "default") {
				  # # No additional theme applied
				# } else if (selected_theme == "theme_economist") {
				  # p <- p + ggthemes::theme_economist()
				# } else if (selected_theme == "theme_tufte") {
				  # p <- p + ggthemes::theme_tufte()
				# } else if (selected_theme == "theme_minimal") {
				  # p <- p + theme_minimal()
				# } else if (selected_theme == "theme_classic") {
				  # p <- p + theme_classic()
				# } else if (selected_theme == "theme_void") {
				  # p <- p + theme_void()
				# } else if (selected_theme == "theme_solarized(light)") {
				  # p <- p + ggthemes::theme_solarized(light = TRUE)
				# } else if (selected_theme == "theme_solarized(dark)") {
				  # p <- p + ggthemes::theme_solarized(light = FALSE)
				# }
		
				if (input$plot_theme != "default") {
				  theme_str <- input$plot_theme

				  if (theme_str == "solarized_light") {
					p <- p + ggthemes::theme_solarized(light = TRUE)
				  } else if (theme_str == "solarized_dark") {
					p <- p + ggthemes::theme_solarized(light = FALSE)
				  } else {
					# Split the string into package and function name
					parts <- strsplit(theme_str, "::")[[1]]
					theme_func <- getFromNamespace(parts[2], ns = parts[1])
					p <- p + theme_func()
				  }
				}
				
				x_angle <- input$x_angle %||% 0
				y_angle <- input$y_angle %||% 0

				p <- p + theme(
				  axis.text.x = element_text(angle = x_angle, vjust = 1, hjust = 1),
				  axis.text.y = element_text(angle = y_angle, vjust = 1, hjust = 1)
				)
				

				if (input$plot_title != "") {
				  p <- p + ggtitle(input$plot_title)+
							theme(plot.title = element_text(hjust = 0.5)) #hjust = 0 → left, 0.5 → center, 1 → right
				}
				if (input$x_axis_label != "") {
				  p <- p + xlab(input$x_axis_label)
				}
				if (input$y_axis_label != "") {
				  p <- p + ylab(input$y_axis_label)
				}
				
				# Keep the ggplot version for downloads: for a pie chart on the plotly canvas,
				# p is replaced by a plot_ly() object below, which ggsave() cannot write
				p_for_download <- p
				observe({
					#`p_for_download` is the ggplot object (not the plotly object)
					current_plot_obj(p_for_download)
				})

			if(FALSE){
				if (input$plot_type %in% c("scatter")){
					#plotly_obj <- ggplotly(p, tooltip = "text", source = "myplot") %>%
					#	plotly::style(customdata = bsky_temp_df$row_id, traces = 1)
					
					#plotly_obj <- ggplotly(p, tooltip = "text", source = "myplot") #%>%
						#plotly::style(customdata = bsky_temp_df$row_id)
					
					#plotly_obj <- plotly::event_register(plotly_obj, "plotly_click")
					
					# ggplotly(p, tooltip = "text") %>%
						# style(customdata = bsky_temp_df$row_id, traces = 1)
					
					# ggplotly(p) %>% layout(dragmode = "select")
					# or use dragmode = "lasso"
					
					
					ggplotly(p, tooltip = "text") %>%
						  style(customdata = bsky_temp_df$row_id, traces = 1) %>%
							 plotly::layout(dragmode = "select")
				}else{
					ggplotly(p)
				}
			}
			
			if(input$plot_engine == "plotly" && input$plot_type %in% c("pie")){
				p = plot_ly(
				  data = pie_df,
				  labels = ~get(input$group_var),
				  values = ~n,
				  type = 'pie'
				) %>%
				plotly::layout(
					title = list(
					  text = paste("Pie Chart of", input$group_var),
					  x = 0.5,   # centers the title
					  xanchor = "center",
					  yanchor = "top"
					)
				)
				
				#layout(title = paste("Pie Chart of", input$group_var))
				#return(p)
			}
			
			#bsky_temp_df_global = bsky_temp_df
			return(p) #return the final ggplot object (unless plotly pie chart)
			
			}
		}
	  })
	  
		# ggplot output (static)
		output$ggplot_canvas <- renderPlot({
			req(base_plot())
			
			if (input$plot_type == "imr") {
				imr_obj <- base_plot()
				# Use gridExtra to stack I and MR charts vertically
				if (!requireNamespace("gridExtra", quietly = TRUE)) {
				  # Fallback: print just the I chart with a note
				  print(imr_obj$I + labs(caption = "Install 'gridExtra' to show MR chart below"))
				} else {
				  gridExtra::grid.arrange(imr_obj$I, imr_obj$MR, nrow = 2)
				}
			} else {
				base_plot()
			}
		})

		# plotly output (interactive)
		output$plotly_canvas <- renderPlotly({
			req(base_plot())
			#ggplotly(base_plot())
			if (input$plot_type %in% c("scatter")){
				ggplotly(base_plot(), tooltip = "text") %>%
							  #style(customdata = bsky_temp_df_global$row_id, traces = 1) %>%
								plotly::layout(dragmode = "lasso")
			} else if (input$plot_type == "imr") {
				imr_obj <- base_plot()
				
				# Convert each sub-chart; suppress ggplotly's auto title
				p_I_ly  <- ggplotly(imr_obj$I,  tooltip = "text") %>%
				  plotly::layout(title = "")
				p_MR_ly <- ggplotly(imr_obj$MR, tooltip = "text") %>%
				  plotly::layout(title = "")
				
				# Remove duplicate legends from MR panel
				for (i in seq_along(p_MR_ly$x$data)) {
				  p_MR_ly$x$data[[i]]$showlegend <- FALSE
				}
				
				# Stack the two panels vertically.
				# margin = 0.10 gives clean separation between I-chart x-axis label
				# and MR chart title for both faceted and non-faceted layouts.
				combined <- plotly::subplot(
				  p_I_ly, p_MR_ly,
				  nrows   = 2,
				  shareX  = FALSE,
				  titleY  = TRUE,
				  titleX  = TRUE,
				  heights = c(0.5, 0.5),
				  margin  = 0.10
				)
				
				# ----------------------------------------------------------------
				# Per-facet stats helper — "FacetName: CL=x UCL=y LCL=z"
				# Uses plain text facet name (no nested HTML tags — not supported
				# inside <span> in plotly annotation text)
				# ----------------------------------------------------------------
				make_facet_stats_line <- function(limits_df, cl_col, ucl_col, lcl_col, fv) {
				  parts <- sapply(seq_len(nrow(limits_df)), function(k) {
					paste0(as.character(limits_df[[fv]][k]), ": ",
						   "CL=",  round(limits_df[[cl_col]][k],  3),
						   " UCL=", round(limits_df[[ucl_col]][k], 3),
						   " LCL=", round(limits_df[[lcl_col]][k], 3))
				  })
				  paste(parts, collapse = "  |  ")
				}
				
				# ----------------------------------------------------------------
				# Build title text — merge chart name + per-facet stats into one
				# annotation using <br> so both lines anchor together above the plot
				# ----------------------------------------------------------------
				if (imr_obj$has_facet && !is.null(imr_obj$facet_limits)) {
				  fv  <- imr_obj$facet_var
				  lim <- imr_obj$facet_limits
				  i_facet_line  <- make_facet_stats_line(lim, ".I_bar",  ".I_UCL",  ".I_LCL",  fv)
				  mr_facet_line <- make_facet_stats_line(lim, ".MR_bar", ".MR_UCL", ".MR_LCL", fv)
				  i_title_text  <- paste0("<b>Individuals (I) Chart</b><br>",
										  i_facet_line)
				  mr_title_text <- paste0("<b>Moving Range (MR) Chart</b><br>",
										  mr_facet_line)
				} else {
				  i_title_text  <- paste0("<b>Individuals (I) Chart</b>  |  n=", imr_obj$stats$n,
										  "  CL=",  round(imr_obj$stats$I_bar,  3),
										  "  UCL=", round(imr_obj$stats$I_UCL,  3),
										  "  LCL=", round(imr_obj$stats$I_LCL,  3))
				  mr_title_text <- paste0("<b>Moving Range (MR) Chart</b>  |  ",
										  "CL=",   round(imr_obj$stats$MR_bar, 3),
										  "  UCL=", round(imr_obj$stats$MR_UCL, 3),
										  "  LCL=0")
				}
				
				# With margin=0.10 and heights=c(0.5,0.5):
				#   I  domain: y = [0.55, 1.00]
				#   MR domain: y = [0.00, 0.45]
				#   MR title sits at y=0.45, yanchor="bottom" → just above MR domain
				mr_title_y <- 0.45
				
				# Top margin: two-line title (faceted) needs more room above canvas
				top_margin <- if (imr_obj$has_facet) 60 else 35
				
				annots <- list(
				  list(text = i_title_text,  x = 0.5, xref = "paper",
					   y = 1.02, yref = "paper",
					   xanchor = "center", yanchor = "bottom",
					   showarrow = FALSE, font = list(size = 13)),
				  list(text = mr_title_text, x = 0.5, xref = "paper",
					   y = mr_title_y, yref = "paper",
					   xanchor = "center", yanchor = "bottom",
					   showarrow = FALSE, font = list(size = 13))
				)
				
				# OOC counts — right-aligned red beside each chart title
				if (imr_obj$stats$ooc_I > 0) {
				  annots <- c(annots, list(list(
					text = paste0("<b>OOC pts: ", imr_obj$stats$ooc_I, "</b>"),
					x = 0.99, xref = "paper", y = 1.02, yref = "paper",
					xanchor = "right", yanchor = "bottom",
					showarrow = FALSE, font = list(size = 13, color = "red")
				  )))
				}
				if (imr_obj$stats$ooc_MR > 0) {
				  annots <- c(annots, list(list(
					text = paste0("<b>OOC pts: ", imr_obj$stats$ooc_MR, "</b>"),
					x = 0.99, xref = "paper", y = mr_title_y, yref = "paper",
					xanchor = "right", yanchor = "bottom",
					showarrow = FALSE, font = list(size = 13, color = "red")
				  )))
				}
				
				combined %>% plotly::layout(
				  title  = "",
				  legend = list(tracegroupgap = 0, itemsizing = "constant"),
				  margin = list(t = top_margin, b = 40, l = 60, r = 20),
				  annotations = annots
				)
			} else if (input$plot_type == "interval") {
				ggplotly(base_plot(), tooltip = "text")
			} else {
				ggplotly(base_plot())
			}
		})

	  # Export button to save the dataset if any filtering of columns applied to the selected dataset
	  # output$export_data <- downloadHandler(
		# filename = function() paste0("filtered_data_", Sys.Date(), ".csv"),
		# content = function(file) {
		  # write.csv(filtered_data(), file, row.names = FALSE)
		# }
	  # )
	}

	shinyApp(ui, server)
}


BSkyGraphBuilderSubprocLaunchInternal.OLD <- function(tempDatasetRDataFilePath = c(), port_to_use = NULL, graph_area_height = 600, graphBuilderTitle = c("BlueSky Statistics Interactive Graph Builder")) {

library(future)

	num_workers_threads = 2 
	
	# Filter dataset names to include only those that are NOT all NA or all ''
	valid_datasets <- Filter(function(df_name) {
		df <- get(df_name, envir = .GlobalEnv)
		if (!is.data.frame(df)) return(FALSE)

		# For each column, check if it's all NA or blank (if character)
		all_empty <- sapply(df, function(col) {
			if (is.character(col)) {
				all(is.na(col) | col == "")
			} else {
				all(is.na(col))
			}
		})
	# Return TRUE if at least one column is not all empty
	!all(all_empty)
	}, uadatasets$name)

	# Save only valid datasets
	if (length(valid_datasets) > 0) {
		invalid_datasets <- setdiff(uadatasets$name, valid_datasets)
		if (length(invalid_datasets) > 0) {
			message("The following datasets (either all empty or all NAs) were excluded from the Graph Builder:\n", paste(invalid_datasets, collapse = ", "))
		}
		
		save_tmp_dataset_file = if(length(tempDatasetRDataFilePath) == 0)paste0(tempdir(),'/bsky_open_dataframes.RData')else tempDatasetRDataFilePath
		save(list = valid_datasets, file= save_tmp_dataset_file, envir = .GlobalEnv)
	} else {
		message("No valid datasets to launch the Graph Builder i.e. all open datasets are either all empty or NAs: ", paste0(uadatasets$name,collapse=', '))
		return(invisible())
	}
	
	#number_of_cores <- availableCores()
	#number_of_subprocess_active_workers <- nbrOfWorkers()
	
	if (!inherits(plan(), "multisession") || nbrOfWorkers() == 1) {
		plan(multisession, workers = num_workers_threads)
		#plan(multisession)
	}

	# Kill all workers if too many are running (likely leftovers)
	# if (number_of_subprocess_active_workers > (0.5 * number_of_cores)) {
		# #future::shutdownWorkers()
		# future::plan(future::sequential)
		# gc()
		# #future::plan(multisession, workers = num_workers_threads)
		# plan(multisession)
	# }

	# Port for the Graph Builder Shiny local web server app to coomunicate with the shiny Graph Builderbrowser client
	# port_to_use <- httpuv::randomPort()
	
	if(is.null(port_to_use)) port_to_use <- 2468
	
	proceed_to_launch_subprocess = TRUE
	
	if(exists("bsky_graphBuilder_subprocess_handle", envir = .GlobalEnv)) {
		old_handle <- get("bsky_graphBuilder_subprocess_handle", envir = .GlobalEnv)
		if (inherits(old_handle, "ClusterFuture")){
			tryCatch({
			  if (!resolved(old_handle)) {
				if (is.function(old_handle$cancel)) {
				  message("Cleaning up previously running BlueSky Statistics Graph Builder subprocess...")
				  old_handle$cancel()
				  bsky_graphBuilder_subprocess_handle <- NULL
				  future::plan(future::sequential)
				  gc()
				  future::plan(multisession, workers = num_workers_threads)
				} else {
				  message("There is a BlueSky Statistics Graph Builder already running. Close and quit that first before launching another one")
				  proceed_to_launch_subprocess = FALSE
				}
			  }
			}, error = function(e) {
				#Error handler hook
				#message("Error during subprocess resolution/cleanup: ", e$message)
				message("Initializing ...")
				
				bsky_graphBuilder_subprocess_handle <- NULL
				future::plan(future::sequential)
				gc()
				future::plan(multisession, workers = num_workers_threads)
				proceed_to_launch_subprocess = TRUE
			})
		}
	}

	if(proceed_to_launch_subprocess){
		tryCatch({
			# Launch new subprocess and store handle in global environment
			assign("bsky_graphBuilder_subprocess_handle", future({
				tempDatasetRDataFilePath_to_load = save_tmp_dataset_file
				
				library(shiny)
				library(ggplot2)
				library(ggthemes)
				library(dplyr)
				library(plotly)
				library(scales)

				#shiny::runApp(BSkyGraphBuilderInternalCore(tempDatasetRDataFilePath = tempDatasetRDataFilePath_to_load), port = port_to_use, launch.browser = FALSE)
				shiny::runApp(BSkyGraphBuilderInternalCore(tempDatasetRDataFilePath = tempDatasetRDataFilePath_to_load, graph_area_height = graph_area_height, graphBuilderTitle = graphBuilderTitle), port = port_to_use, launch.browser = TRUE)
			}), envir = .GlobalEnv)

			Sys.sleep(1)
			#browseURL(sprintf("http://127.0.0.1:%d", port_to_use))
			# Delay to allow server to bind before launching browser
			#Sys.sleep(1.5)
			#browseURL(sprintf("http://127.0.0.1:%d", port_to_use))
	
			cat(sprintf("BlueSky Statistics Graph Builder app launched in a browser. See http://127.0.0.1:%d in your browser.\n", port_to_use))
		}, error = function(e) {
				#Error handler hook
				message("Error launching BlueSky Statistics Graph Builder: ", e$message)
				proceed_to_launch_subprocess = FALSE
			}
		)
	}
	return(invisible())
}


BSkyGraphBuilderSubprocLaunchMain.OLD <- function(tempDatasetRDataFilePath = c(), port_to_use = NULL, graph_area_height = 600, graphBuilderTitle = c("BlueSky Statistics Interactive Graph Builder")) {
	BSkyGraphBuilderSubprocLaunchInternal(tempDatasetRDataFilePath = tempDatasetRDataFilePath, port_to_use =port_to_use, graph_area_height = graph_area_height, graphBuilderTitle = graphBuilderTitle)
}