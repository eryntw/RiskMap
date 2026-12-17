## EPBC filtering and fixed-ramp plotting (picked up by tar_source()) ##
## clean_taxon(), find_taxon_col() and report_coverage() live in coverage_functions.R

# pressure$epbc_status: 0 = not listed, anything else = EPBC listed
list_epbc_taxa <- function(pressure) {
  stopifnot("no epbc_status column in pressure" = "epbc_status" %in% names(pressure))
  taxa <- clean_taxon(pressure[[find_taxon_col(pressure)]])
  # which() drops NA status; NAs are reported by filter_epbc_sdm()
  unique(taxa[which(pressure$epbc_status != 0)])
}

# Returns $data (rows of vuln_sdm_tbl for EPBC species) and $diagnostics
filter_epbc_sdm <- function(vuln_sdm_tbl, pressure) {
  pressure_taxa <- clean_taxon(pressure[[find_taxon_col(pressure)]])
  sdm_taxa <- clean_taxon(vuln_sdm_tbl[[find_taxon_col(vuln_sdm_tbl)]])
  epbc_taxa <- list_epbc_taxa(pressure)
  
  data <- vuln_sdm_tbl[sdm_taxa %in% epbc_taxa, ]
  
  stopifnot("No EPBC species matched: check species names" = nrow(data) > 0)
  
  list(
    data = data,
    diagnostics = list(
      # use report_coverage() to see why each one is missing
      not_on_any_map = setdiff(epbc_taxa, sdm_taxa),
      status_missing = unique(pressure_taxa[is.na(pressure$epbc_status)])
    )
  )
}
