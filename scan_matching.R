# Original Version: W:\ShellFolders\Documents\01People\03Lochlan\2025\PHD\LandMarkingV3\Source_DirSearches_20250728.R
# This is built to be used in WINDOWS only - it may work in other operating systems, but no guarantee exists.
# list of dependencies (validated 14-Jun-2026)
# Base packages (no install required) # base,tools, utils
# install.packages("tidyverse")       # installs: dplyr, tibble, stringr, tidyr
# install.packages("fs")
# install.packages("checkmate")
# install.packages('openxlsx2')       # used to change xlxs file.
# install.packages("readxl")          # used for reading the master spreadsheet
#                                       (handles some problems more cleanly than openxlxs2 e.g. trailing spaces)
#
# NOTE:
#  The explicit package specification (eg tools::file_ext) is used throughout the functions,
#  hence there is no need for the library functions that would otherwise be required.

apc_clean_suffix <- function(plst_suffix) base::ifelse(substr(plst_suffix,1,1)=="_",plst_suffix,paste0("_",plst_suffix))



apc_scan_dir <- function(pstr_path, pstr_pattern = "*")
  # pstr_path = folder to be scanned
  # pstr_pattern = file name pattern (typically extension) to filter files
  #                Note: utils::glob2rx is used to convert windows style wildcards
  #                      to the GREP style reauired (i.e. '*.ply' → "^.*\\.ply$")
  # return --------------------------------------------------->
  #       A tibble: n × 3 (where n is number of matching files found) - field names self explanatory.
  #          file_ext file_match              file_path
  #          <chr>    <chr>                  <chr>
  #        1 txt      Carinodens_belgicus    ./txt_files/Carinodens_belgicus.txt
  #        2 txt      Mosasaurus_lemmonieri  ./txt_files/Mosasaurus_lemmonieri.txt
{
 lst_files <- list.files(path = pstr_path, pattern = utils::glob2rx(pstr_pattern), full.names = TRUE, recursive = FALSE, ignore.case = TRUE)
  df_rtn <- tibble::as_tibble_col(lst_files, column_name = "file_path")
  df_rtn <- df_rtn |>
    dplyr::mutate(file_match = tolower(tools::file_path_sans_ext(fs::path_file(file_path))), .before=1) |>
    dplyr::mutate(file_base = tools::file_path_sans_ext(fs::path_file(file_path)), .before=1) |>
    dplyr::mutate(file_ext = tools::file_ext(file_path))
  return(df_rtn)
}

#==========================================================================================================
apc_compare_dir <- function(pstr_path_A, pstr_pattern_A,
                            pstr_path_B, pstr_pattern_B,
                            plst_suffix = c('A','B'))
  # Input --------------------------------------------------->
  # pstr_path_? = folder to be scanned for source '?'
  # pstr_pattern_? = file name pattern (typically extension) to filter files '?'
  # plst_suffix = field name suffix to use during the combine (note: automatically adds a preceding '_' unless included already)
  # return --------------------------------------------------->
  # A tibble: 4 × 9
  # Comments below assume default used for plst_suffix
  # Rows: Count of superset of 2 directories
  # Columns: 9
  # $ sample_id     <chr> lower case file name base (used to match between directories)
  # $ nr_files      <int> 2 = file in both directories, 1 = file only found in one of the directories
  # $ file_base_A   <chr> File name-base of file found in directoy A (using case returned by Windows)
  # $ file_path_A   <chr> File path of file in directoy A
  # $ file_ext_A    <chr> File extension of file found in directoy A
  # $ file_base_B   <chr> File name-base of file found in directoy B (using case returned by Windows)
  # $ file_path_B   <chr> File path of file in directoy B
  # $ file_ext_B    <chr> File extension of file found in directoy B
  # $ sample_case   <chr> Actual case File name-base (using case returned by Windows so helpful for GREP on file name)
  #                                           Will be from Directory A if file found there, otherwise Directory B

{
  plst_suffix <- apc_clean_suffix(plst_suffix)
  df_A <- apc_scan_dir(pstr_path = pstr_path_A, pstr_pattern_A)
  df_B <- apc_scan_dir(pstr_path = pstr_path_B, pstr_pattern_B)

  df_rtn <- dplyr::full_join(df_A, df_B, by="file_match", suffix=plst_suffix)
  df_rtn <- dplyr::relocate(df_rtn, sample_id=file_match)
  df_rtn <- dplyr::mutate(df_rtn,"nr_files"=0L, .after=1)
  for (str_suffix in plst_suffix) {
    var_name = paste("file_path", str_suffix, sep="")
    df_rtn <- df_rtn |>
      dplyr::mutate(nr_files=nr_files+ifelse(is.na(!!as.name(var_name)),0L,1L))
  }
  df_rtn <- df_rtn |>
    dplyr::mutate(sample_case = dplyr::coalesce(df_rtn[[paste0("file_base",plst_suffix[1])]],
                                              df_rtn[[paste0("file_base",plst_suffix[2])]]))
  return(df_rtn|>
           dplyr::arrange(sample_id))
}
apc_build_specimen_list <- function(pstr_path_A, pstr_pattern_A, pstr_path_B, pstr_pattern_B,
                                    plst_suffix,
                                    pstr_master_file_path=file.path(getwd(),"Specimen_Master.xlsx"),
                                    pstr_master_sheet_name="Teeth")
{
  # Input --------------------------------------------------->
  # pstr_path_? = folder to be scanned for source '?'
  # pstr_pattern_? = file name pattern (typically extension) to filter files '?'
  # plst_suffix = field name suffix to use during the combine (note: automatically adds a preceding '_' unless included already)
  # pstr_master_file_path = file path for the excel spreadsheet to be used as a master list.
  # pstr_master_sheet_name = Worksheet name where the master list can be found
  #                          Note: this sheet must have a column labeled sample_id to allow the join.
  #                                It can have as many other columns as required.
  #       ************* Columns matching the ones documented below will be removed *************
  # return = tibble ------------------------------------------>
  # note - below assumes plst_suffix of c('txt','ply') was passed into the function
  # sample_id        <chr> file name in lower case (used to join the scanned files with the master list read from pstr_master_file_path
  # nr_files         <int> Number of files located
  # file_status      <chr> File Status: "BOTH" = 2 files found, otherwise the extension of the found file ('PLY' or 'TXT')
  # file_base_txt    <chr> Base file name of TXT file (NA = no text file found).
  # file_path_txt    <chr> Full file path of TXT file.
  # file_ext_txt     <chr> File extension of TXT file.
  # file_base_ply    <chr> Base file name of PLY file (NA = no mesh file found).
  # file_path_ply    <chr> Full file path of PLY file.
  # file_ext_ply     <chr> File extension of PLY file.
  # sample_case      <chr> File name-base of file (using case returned by Windows so helpful for GREP on file name)
  # in.mstr          <lgl> TRUE, FALSE, TRUE,
  # ...              <???> One or more columns read from the excel master file.  #
  # ================================================================= read directories for files
  # Build list of PLY & TXT files
  # add '_' to suffix if not done by user
  plst_suffix = apc_clean_suffix(plst_suffix)
  # scan both directories and return list of files
  df_matched <- apc_compare_dir(pstr_path_A, pstr_pattern_A, pstr_path_B, pstr_pattern_B, plst_suffix)
  # Determine if both files found, but
  df_matched <-df_matched |>
    dplyr::mutate(file_status = stringr::str_to_upper(
      dplyr::coalesce(ifelse(df_matched$nr_files==2,"Both",NA),
                      df_matched[[paste0("file_ext",plst_suffix[1])]],
                      df_matched[[paste0("file_ext",plst_suffix[2])]])),
      .after=nr_files)
  # =================================================================  read master dataset.
  df_master <- readxl::read_xlsx(path=pstr_master_file_path,
                                 sheet=pstr_master_sheet_name,
                                 .name_repair = "universal")
  #                                                            remove column names in master used by apc_compare_dir
  vct_fld_excl = names(df_matched)                                     # get list of names
  vct_fld_excl = c(vct_fld_excl, "in.mstr")                            # add 'in.mstr' to the list (probably redundant but ...)
  vct_fld_excl <- vct_fld_excl[!vct_fld_excl %in% c("sample_id")]      # need to retain the join column
  vct_fld_excl <- vct_fld_excl[vct_fld_excl %in% names(df_master)]     # only retain the columns that exist in the master
  df_master <- df_master |> dplyr::select(!all_of(vct_fld_excl))       # remove columns in the vector list
  df_master <- df_master |> dplyr::mutate(in.mstr = TRUE)              # add column that shows the sample_id is in the master
  stopifnot("'sample_id' column not found in Spreadsheet - cannot join" = "sample_id" %in% names(df_master))
  if (length(vct_fld_excl)>0) {
    cat("Following columns removed because they are reserved names: ")
    cat(vct_fld_excl,sep = ", ") }
  # =================================================================  join master to current list of files
  df_joined <- df_matched |>
    dplyr::left_join(df_master,
                     by=dplyr::join_by(sample_id),
                     suffix=c(".cur",".mstr"))
  df_joined <- df_joined |>
    dplyr::mutate(in.mstr=dplyr::if_else(in.mstr,TRUE,FALSE,missing = FALSE),
                  .after=sample_id)

  return(df_joined)
}
apc_specimens_to_process <-function(pdf_specimens, plst_path_fields, pstr_fld_master_process, pflg_include_new = TRUE) {
  # Input --------------------------------------------------->
  # pdf_specimens = tibble with list of specimens
  # plst_path_fields = vector with the column names of the 2 file paths
  # pstr_fld_master_process = column name of boolean process flag (typically read from master)
  # pflg_include_new = default to include or exclude specimens
  # return = modified tibble -------------------------------->
  # column process.cur will be TRUE if:
  #                                    - Both files exist
  #                                    - the 'Process' flag (pstr_fld_master_process) is TRUE
  #                                      IF the 'Process' flag is NE (e.g. a new file)
  checkmate::assertAtomicVector(plst_path_fields,len=2,unique = TRUE,any.missing = FALSE)
  checkmate::assertTibble(pdf_specimens,min.rows = 1)
  checkmate::assertSubset(plst_path_fields,names(df_specimens))
  df_rtn_val <- pdf_specimens|>
    dplyr::mutate(process.cur= !dplyr::if_any(.cols = all_of(plst_path_fields), .fns = is.na), .after=sample_id)
  if(!missing(pstr_fld_master_process)) {
    checkmate::assertSubset(pstr_fld_master_process,names(df_specimens))
    df_rtn_val <- df_rtn_val |> dplyr::mutate(process.cur= (process.cur & tidyr::replace_na(pdf_specimens[[pstr_fld_master_process]],
                                                                                            replace=pflg_include_new)))
  }
}

apc_specimens_smmy <- function(pdf_smmy) {
  # Does a quick summary of the output from apc_build_specimen_list
  lst_msg <- c("====================================",
               "Summary of disk scan",
               "------------------------------------")
  lst_msg <- append(lst_msg, sprintf("%s specimens flagged for processing",
                                     pdf_smmy |> dplyr::filter(process.cur) |> nrow()))

  lst_msg <- append(lst_msg, "====================================")
  lst_msg <- append(lst_msg, sprintf("Total of %s specimens have files",
                                     pdf_smmy |> nrow()))
  lst_msg <- append(lst_msg, sprintf("%s specimens have both files",
                                     pdf_smmy |> dplyr::filter(file_status=="BOTH") |> nrow() |>
                                       format(width=3)))
  lst_msg <- append(lst_msg, sprintf("%s specimens have only PLY file",
                                     pdf_smmy |> dplyr::filter(file_status == "PLY") |> nrow() |>
                                       format(width=3)))
  lst_msg <- append(lst_msg, sprintf("%s specimens have only TXT file",
                                     pdf_smmy |> dplyr::filter(file_status == "TXT") |> nrow() |>
                                       format(width=3)))
  lst_msg <- append(lst_msg,"------------------------------------")

  lst_msg <- append(lst_msg, sprintf("%s  new specimens not in the master",
                                     pdf_smmy |> dplyr::filter(in.mstr==FALSE) |> nrow() |>
                                       format(width=3)))

  # cat(lst_msg,sep = '\n')
  return(paste0(lst_msg,collapse = '\n'))
}


apc_opcr_scan <- function(plst_samples,
                          pstr_suffix = "opcr",
                          pstr_extension = "ply",
                          pstr_fldr_path = file.path(getwd(),pstr_suffix)) {
  # scans a directory for files matching the return from apc_build_specimen_list
  #
  # Input --------------------------------------------------------------------->
  # plst_samples = list with list of specimens
  # pstr_suffix = suffix to be used for field names (allows for joining the return back to the input if required)
  # pstr_extension = extension
  # pstr_fldr_path = path string for foleder to be scanned.
  # return = tibble ---------------------------- (assuming pstr_suffix = "opcr")
  # Rows:  will match the length of plst_samples
  # Columns: 4
  # sample_id    <chr> sample_id from plst_samples
  # Files.OK     <lgl> TRUE=single file found with same starting file-name
  # Files.Path   <chr> Full path of found file in new path
  #                          <Multiple> = 2 or more files found
  #                          <None> = No files found.
  # nr_opcr      <dbl> Number of files found
  # ============================================================================

  checkmate::assert_directory_exists(pstr_fldr_path)
  df_rtnval = tibble::tibble(sample_id=character(),
                             Files.OK=logical(),
                             Files.Count=integer(),
                             Files.Path=character())
  for (str_file_base in plst_samples) {
    # print(paste(">","----------",str_file_base))
    #df <- apc_scan_dir(pstr_fldr_path,paste0(str_file_base,"*.",pstr_extension))
    df <- apc_scan_dir(pstr_path = pstr_fldr_path,
                       pstr_pattern = paste0(str_file_base,
                                             '*',
                                             pstr_suffix,
                                             "*.",
                                             pstr_extension))
    if (nrow(df)==1) {
      df_rtnval <- df_rtnval |>
        tibble::add_row(sample_id=str_file_base,
                        Files.Path=df$file_path,
                        Files.OK=TRUE,
                        Files.Count=1)}
    else if (nrow(df)>1) {
      df_rtnval <- df_rtnval |>
        tibble::add_row(sample_id=str_file_base,
                        Files.Path="<Multiple>",
                        Files.OK=FALSE,
                        Files.Count=nrow(df))}
    else {
      df_rtnval <- df_rtnval |>
        tibble::add_row(sample_id=str_file_base,
                        Files.Path="<None>",
                        Files.OK=FALSE,
                        Files.Count=0)}
  }
  df_rtnval <- df_rtnval |>
    dplyr::mutate(Files.Base = tools::file_path_sans_ext(fs::path_file(Files.Path)), .after=Files.Path)
  # Crude method of fixing the names to use the extension
  # lst_colnames <- c("sample_id", paste(c("str_file_path","flg","nr"),pstr_suffix,sep = "_"))
  # colnames(df_rtnval) <- lst_colnames
  return(df_rtnval)
}
apc_master_clean_add <- function(pdf_mstr,
                                 pcolumn_join = length(names(pdf_mstr)),
                                 plst_fields_add = list(OK = FALSE))
{
  # ============================================================================
  # pdf_master = tibble to be cleaned.
  # pcolumn_join = column for fields to follow (number or name of field)
  # plst_fields_add = named list of columns  to be added to the master read.
  #               NB: if the column name already exists an error will happen.
  #               eg: list(Files.OK = FALSE, Files.Count=0L, Files.Path="")
  # ============================================================================

  apc_master_clean_chk(pdf_mstr, names(plst_fields_add))
  # none of the
  # reverse sequence so the add_column delivers the same sequence that is in the list call
  plst_fields_add <- plst_fields_add |> rev()
  # step through each field in list.
  for (str_name in names(plst_fields_add))
  {
    cat("Adding ", str_name," ",plst_fields_add[[str_name]],"\n")
    pdf_mstr <- pdf_mstr |> tibble::add_column("{str_name}" := plst_fields_add[[str_name]], .after = pcolumn_join)
  }
  return(pdf_mstr)
}
apc_master_clean_chk <- function(pdf_mstr,
                                 plst_fields = list("OK"))
{
  # ============================================================================
  # pdf_master = tibble to be cleaned.
  # pstr_column_join = column for fields to follow
  # plst_fields_add = named list of columns  to be added to the master read.
  #               NB: if the column name already exists an error will happen.
  #               eg: list(Files.OK = FALSE, Files.Count=0L, Files.Path="")
  # ============================================================================
  flg_error = FALSE
  for (str_name in plst_fields)
  {
    # If name found already in the spreadsheet then kill the run.
    if (str_name %in% names(pdf_mstr))
    {flg_error = TRUE
    cat(paste0("'",str_name,"'"),"found as one of the column names","\n")
    }
  }
  if (flg_error) stop("Columns found already in the master")
  return(!flg_error)
}

apc_master_get <- function(pstr_master_file_path,
                           pstr_master_sheet_name  = "Master",
                           pstr_column_join = 'sample_id')
{
  # ============================================================================
  # imports a spreadsheet to set up a dataframe to be used
  #
  # Input --------------------------------------------------------------------->
  # pstr_master_file_path = file path for Excel Workbook
  # pstr_master_sheet_name = page name of data page
  # pstr_column_join = column required to be in the spreadsheet data
  #                    this column is to be used for joining data to other
  #                    dataframes
  # plst_fields_reqd = list of columns that will be used in later code
  #                     → error if found
  #
  # return = tibble ----------------------------
  # data from page pstr_master_sheet_name in  pstr_master_file_path
  # ============================================================================
  checkmate::assert_file_exists(pstr_master_file_path)
  df_rtn <- readxl::read_xlsx(path=pstr_master_file_path,
                              sheet=pstr_master_sheet_name,
                              .name_repair = "universal")

  cat('Checking for', pstr_column_join, 'column in spreadsheet to use for joins','\n')
  stopifnot("Column not found in Spreadsheet - cannot scan" = pstr_column_join %in% names(df_rtn))
  return(df_rtn)
}

apc_master_add_new <- function(pstr_master_file_path, pdf_specimens) {
  # identifies new sample_id's found and adds a list of them to the master spreadsheet.
  # **** REQUIRES the file to already exist ****
  if (!("sample_case" %in% names(pdf_specimens))) {
    if("sample_case.cur" %in% names(pdf_specimens)) {
      pdf_specimens <- dplyr::rename(pdf_specimens,sample_case=sample_case.cur)}
    else stop("Data frame does not include either 'sample_case' or 'sample_case.cur' column")
  }
  if (!("file_status" %in% names(pdf_specimens))) {
    if("file_status.cur" %in% names(pdf_specimens)) {
      pdf_specimens <- dplyr::rename(pdf_specimens,file_status=file_status.cur)}
    else stop("Data frame does not include either 'file_status' or 'file_status.cur' column")
  }


  df_export <- pdf_specimens |> dplyr::filter(in.mstr==FALSE) |> dplyr::select(sample_id,sample_case,file_status)

  if (nrow(df_export) > 0) {
    # 3. Load the existing workbook into R
    wb <- openxlsx2::wb_load(pstr_master_file_path)

    # 4. Add a new, empty worksheet to the workbook object
    new_sheet_name <- paste0("New_",gsub("[.-]","_",format(Sys.time(), "%Y%m%d-%H%M%OS6")))
    wb <- openxlsx2::wb_add_worksheet(wb, sheet = new_sheet_name)

    # 5. Write the tibble data to the new worksheet
    # The wb_add_data function automatically handles tibbles
    wb <- openxlsx2::wb_add_data( wb,
                                  sheet = new_sheet_name,
                                  x = df_export,
                                  start_col = 1,
                                  start_row = 1)

    # 6. Save the modified workbook (overwriting the original file)
    openxlsx2::wb_save(wb, file = pstr_master_file_path, overwrite = TRUE)
    print(paste(">------------------ ",nrow(df_export),"rows added to sheet ",new_sheet_name,"on Excel master",pstr_master_file_path))}
  else
  {print(">------------------ No new specimens found in data frame.")}
}

# apc_opcr_file_search <- function(pstr_fldr_path,
#                                  pstr_specimen_id,
#                                  pstr_suffix = "opcr",
#                                  pstr_extension = "ply")
# {
#   # ============================================================================
#   # scans a directory for files matching the SpecimenID
#   #>>>>>>>>> scan is case independent <<<<<<<<<
#   # Input --------------------------------------------------------------------->
#   # pstr_fldr_path = path string for foleder to be scanned.
#   # pstr_specimen_id = SpecimenID
#   # pstr_suffix = suffix to be used for file names (allows for joining the return back to the input if required)
#   # pstr_extension = extension
#   #
#   # file is required to:
#   #                      - start with pstr_specimen_id
#   #                      - have the pstr_suffix appear in the file name somewhere after pstr_specimen_id
#   #                      - be of extension pstr_extension
#   #
#   # return = tibble ---------------------------- (assuming pstr_suffix = "opcr")
#   # Rows:  will match the number of files found
#   # Columns: 5
#   # specimen_id <chr> value of pstr_specimen_id (useful for joining...)
#   # file_base   <chr> file base name - case dependent
#   # file_match  <chr> file base name - lower case only.
#   # file_path   <chr> full path of the file
#   # file_ext    <chr> file extension
#   # ============================================================================
#
#
#   # cat('\n',strrep("=",50), pstr_specimen_id, '\n')
#   checkmate::assert_directory_exists(pstr_fldr_path)
#   df_rtn = apc_scan_dir(pstr_path = pstr_fldr_path,
#                         pstr_pattern = paste0(pstr_specimen_id,
#                                               '*',
#                                               pstr_suffix,
#                                               "*.",
#                                               pstr_extension))
#   df_rtn <- df_rtn |> dplyr::mutate(specimen_id = pstr_specimen_id, .before = 1)
#   #print.data.frame(df_files, right = FALSE)
#   return(df_rtn)
# }
