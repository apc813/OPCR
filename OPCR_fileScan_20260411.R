#install.packages("checkmate")

#apc_scan_opcr <- function(
    source(r"{W:/GitHub/morphodirs/scan_matching.R}")
    # =================================================================  read master dataset.
    df_master =  apc_master_get(pstr_master_file_path = r"{W:\GitHub\OPCRv2\TestMaster_20260411.xlsx}",
                              pstr_master_sheet_name = "Master",
                              pstr_column_join = 'sample_id')

  # pdf_specimens = df_master
    pstr_specimen_id = df_master$sample_id[8]
    pstr_suffix = "opcr"
    pstr_extension = "ply"
  # pstr_fldr_path = file.path(getwd(),pstr_suffix)
    pstr_fldr_path = r"{W:\GitHub\OPCRv2\TestData}"






df_test = apc_opcr_file_search(pstr_fldr_path = r"{W:\GitHub\OPCRv2\TestData}",
                               pstr_specimen_id = df_master$sample_id[8])


          # sample_id          <chr> sample_id from pdf_specimens
          # str_file_path_opcr <chr> Full path of found file in new path
          #                          <Multiple> = 2 or more files found
          #                          <None> = No files found.
          # flg_opcr           <lgl> TRUE=single file found with same starting file-name
          # nr_opcr            <dbl> Number of files found
          # ============================================================================

   for (pstr_specimen_id in pdf_specimens$sample_id) {
        }

    stop
    df_rtnval = tibble::tibble(sample_id=character(),
                             str_file_path_tmp=character(),
                             flg_tmp=logical(),
                             nr_tmp=integer())
  for (str_file_base in pdf_specimens$sample_id) {
    cat(strrep("=",50), str_file_base, '\n')}
    # print(paste(">","----------",str_file_base))
    df <- apc_scan_dir(pstr_fldr_path,paste0(str_file_base,"*.",pstr_extension))
    if (nrow(df)==1) {
      df_rtnval <- df_rtnval |>
        tibble::add_row(sample_id=str_file_base,
                        str_file_path_tmp=df$file_path,
                        flg_tmp=TRUE,
                        nr_tmp=1)}
    else if (nrow(df)>1) {
      df_rtnval <- df_rtnval |>
        tibble::add_row(sample_id=str_file_base,
                        str_file_path_tmp="<Multiple>",
                        flg_tmp=FALSE,
                        nr_tmp=nrow(df))}
    else {
      df_rtnval <- df_rtnval |>
        tibble::add_row(sample_id=str_file_base,
                        str_file_path_tmp="<None>",
                        flg_tmp=FALSE,
                        nr_tmp=0)}
  }
  # Crude method of fixing the names to use the extension
  lst_colnames <- c("sample_id", paste(c("str_file_path","flg","nr"),pstr_suffix,sep = "_"))
  colnames(df_rtnval) <- lst_colnames
  # return(df_rtnval)
# }
