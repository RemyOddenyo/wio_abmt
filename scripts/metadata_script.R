library(readr)
library(dplyr)
library(fuzzyjoin)

# Import tables
wio_mpas_var_heirarchy <- read_csv("csv/wio_mpas_var_heirarchy.csv")
wio_var_descriptions <- read_csv("csv/wio_var_descriptions.csv")


# Perform inner join based on a regular expression in one column matching the other
wio_mpas_var_metadata<-inner_join( wio_mpas_var_heirarchy, wio_var_descriptions, 
                                               by = c("colnames(wio_mpas_mfa)"= "Variable ID"))

wio_mpas_var_metadata <- wio_mpas_var_metadata %>%    # rename columns
  rename(variable_id = `colnames(wio_mpas_mfa)`,
         var_category  = `cat_col`,
         var_category_index  = `index`
         )

write_excel_csv(wio_mpas_var_metadata,"wio_mpas_var_metadata.csv")
