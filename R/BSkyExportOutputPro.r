# useRmd = TRUE  : (old method) RMDpath/<exportFilename>.Rmd is rendered to <exportDirPath>/<exportFilename>.html with rmarkdown::render()
# useRmd = FALSE : (new method) the app has already written <exportDirPath>/<exportFilename>.html directly. No render is done.
# Default is TRUE so that an older app (calling with 5 arguments) keeps working exactly as before.
BSkyExportOutputPro <- function(pandocPath, RMDpath, exportDirPath, exportFilename, exportFormat, useRmd = TRUE) #
{
	BSkyFunctionInit()
	
	BSkyErrMsg = paste("BSkyExportOutputPro: Error exporting output : ",sep="")
	BSkyWarnMsg = paste("BSkyExportOutputPro: Warning exporting output : ",sep="")
	BSkyStoreApplicationWarnErrMsg(BSkyWarnMsg, BSkyErrMsg)
	success = FALSE
	bsky_orig_BSkyGetKableAndRmarkdownFormatting = NULL
	bsky_orig_BSkyKabletableStylingOptions = NULL
	tryCatch({
	
			withCallingHandlers({
			
				#Check pandoc path. This is in JS code
				
				##normalizePath(file.path("folder", "subfolder", "file.txt"), mustWork = FALSE)
				RMDfilename = normalizePath(file.path(RMDpath, paste(exportFilename, ".Rmd", sep='')), mustWork = FALSE)
				HTMLfilename = normalizePath(file.path(exportDirPath, paste(exportFilename, ".html", sep='')), mustWork = FALSE)
				# full paths so the output location does not depend on the working directory
				DOCXfilename = normalizePath(file.path(exportDirPath, paste(exportFilename, ".docx", sep='')), mustWork = FALSE)
				PDFfilename = normalizePath(file.path(exportDirPath, paste(exportFilename, ".pdf", sep='')), mustWork = FALSE)
			
				#Need to add the pandoc installation directory path
				Sys.setenv(PATH = paste(Sys.getenv("PATH"), '"',pandocPath,'"', sep = .Platform$path.sep));

				if(isTRUE(useRmd))
				{
					if(!file.exists(RMDfilename)){
						stop(paste("R Markdown file not found:", RMDfilename))
					}
					library(rmarkdown);

					#Save the BSky App's current Kable output table styling settings
					bsky_orig_BSkyGetKableAndRmarkdownFormatting = BSkyGetKableAndRmarkdownFormatting();
					bsky_orig_BSkyKabletableStylingOptions = uadatasets.sk$BSkyKabletableStylingOptions;

					# DOCX, PDF requires HTML so no need of 'if' because it is always needed
					output_html = rmarkdown::render(RMDfilename, output_format = c("html_document"), output_file = HTMLfilename);

					# Restoring of the Kable settings is done in 'finally' because even if render fails, they must be restored.
				}
				else
				{
					# HTML was created by the app (directly from the output). Nothing to render.
					if(!file.exists(HTMLfilename)){
						stop(paste("HTML file not found:", HTMLfilename))
					}
				}

				if(exportFormat == 'HTML'){
					success = TRUE
				}
				if(exportFormat == 'DOCX'){
					library(rmarkdown);
					rmarkdown::pandoc_convert(HTMLfilename, to = "docx", output = DOCXfilename);
					success = TRUE
				}
				if(exportFormat == 'PDF'){
					library(pagedown);
					Sys.setenv(R_HOME = normalizePath(Sys.getenv("R_HOME")) )
					pagedown::chrome_print(input = HTMLfilename, output = PDFfilename) # , wait = 10, timeout = 300);
					success = TRUE
				}
				if(exportFormat == 'PPTX'){
					#output_html = rmarkdown::render(RMDfilename, output_format = c("powerpoint_presentation"));
					success = TRUE
				}
			
			}, warning = BSkyOpenDatafileCommandErrWarnHandler, silent = TRUE)
		}, error = BSkyOpenDatafileCommandErrWarnHandler, 
		finally = {
    		# This block will *always* run and restore values only if the vars are not null.
			if(!(is.null(bsky_orig_BSkyGetKableAndRmarkdownFormatting) || is.null(bsky_orig_BSkyKabletableStylingOptions)))
			{
				do.call(BSkySetKableAndRmarkdownFormatting, unname(bsky_orig_BSkyGetKableAndRmarkdownFormatting));
				uadatasets.sk$BSkyKabletableStylingOptions = bsky_orig_BSkyKabletableStylingOptions;
			}
	})
		

	BSkyFunctionWrapUp()	
	return(success)
}