library(targets)
library(geotargets)
library(tarchetypes)
library(crew)
library(dplyr)

tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages, 
               controller = crew::crew_controller_local(workers = 10))

# tars -------
tars <- yaml::read_yaml("_targets.yaml")
tar_source()

# from other scripts ---------

# targets --------
tar_plan(
  
  ### repo link -------
  tar_target(repo_link, 
             gsub("\\.git$", "", usethis::git_remotes()$origin)
  ),
  
  ### reference bib ------
  # track the .bib files themselves; bibtex::read.bib() drops or alters some entries
  tarchetypes::tar_file(dew_reference, "common/dew_refs.bib"),
  
  tarchetypes::tar_file(reference, "common/refs.bib"),
  
  ### packages bib -------
  tar_target(
    pkg_bib,
    {
      pkgs <- unique(c(renv::dependencies()$Package, "base", "bookdown"))
      knitr::write_bib(pkgs, file = "common/pkgs.bib")
      "common/pkgs.bib"
    },
    format = "file"
  ),
  
  ## merge bibs -------
  # merge as text, see R/merge_bib_files.R
  tar_target(
    all_bib,
    merge_bib_files(c(dew_reference, reference, pkg_bib), "report/all_refs.bib"),
    format = "file"
  ),
  
  ### bib style --------
  tarchetypes::tar_download(bib_style,
                            urls = "https://raw.githubusercontent.com/citation-style-language/styles/master/emu-austral-ornithology.csl",
                            paths = here::here("report", "bib_style.csl")
  ),
  
  ### render style ------
  tarchetypes::tar_file_read(style_docx, 
                             fs::path("common/Styles.docx"),
                             fs::file_copy(!!.x,
                                           here::here("report", "Styles.docx"),
                                           overwrite = TRUE)
  ),
  
  ## yamls --------
  # CHANGED: always re-run, so that new or renamed sections are picked up
  tar_target(bookdown_yaml,
             envTargets::prepare_bookdown_yaml(),
             format = "file",
             cue = tar_cue(mode = "always"))
)