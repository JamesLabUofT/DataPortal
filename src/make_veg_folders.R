library(readxl)
library(dplyr)

save_sheet <- function(sheet_name, excel_path, out_dir, columns_to_drop){
  sheet <- readxl::read_xlsx(excel_path, sheet = sheet_name)
  sheet$YEAR <- format(sheet$DATE, "%Y")
  sheet |> group_by(SITE, PLOT, YEAR) |> 
    select(!all_of(columns_to_drop)) |> 
    group_walk(~ write.csv(.x, file = file.path(out_dir, paste0(paste0(.y$SITE, .y$PLOT, "-", .y$YEAR, "_", sheet_name), ".csv"))))
  
}

save_all_sheets <- function(excel_path, out_dir, sheets_to_drop, columns_to_drop) {
  all_sheets <- readxl::excel_sheets(excel_path)
  sheet_names <- all_sheets[!(all_sheets %in% sheets_to_drop)]
  for (sheet_name in sheet_names){
    sheet_dir <- paste(out_dir, sheet_name, sep="/")
    dir.create(sheet_dir, recursive = T, showWarnings = F)
    
    save_sheet(sheet_name, excel_path, sheet_dir, columns_to_drop)
    }
}

veg_spreadsheet <- "../../../Downloads/SBW_ON_Field_Data_2022.xlsx"

sheets_to_drop <- c("All", "LEGEND")
columns_to_drop <- c("PROJECT", "SITE", "PLOT", "DATE")

save_all_sheets(veg_spreadsheet, "temp", sheets_to_drop, columns_to_drop)
