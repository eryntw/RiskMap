# 090_report.R
library(targets)
library(tarchetypes)

# CHANGED: 2 workers is plenty here, and the duplicate tar_option_set() is gone
tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages, 
               controller = crew::crew_controller_local(workers = 2))

# tars -------
tars <- yaml::read_yaml("_targets.yaml")
tar_source()

# targets --------
tar_plan(
  ## dependencies -------
  # ADDED: file_deps was used below but never defined
  tarchetypes::tar_files(
    file_deps,
    c(
      # report source: index.Rmd, sections and any child Rmds
      fs::path_rel(envTargets::get_deps()[[1]]),
      # made by 080_report_prep.R
      "report/_bookdown.yaml",
      "report/all_refs.bib",
      "report/bib_style.csl",
      "common/Styles.docx",
      "common/dew_docx.lua",
      "common/gt_word.R",   # prints gt tables in Word
      list.files("R/report", pattern = "\\.R$", recursive = TRUE, full.names = TRUE),   # functions used in the chapters
      "report/figures/framework_chart.png",   # drawn by common/framework_chart.R
      # results and settings used in the aims, methodology and results chapters (0010, 0020 to 0023, 0030)
      "settings/scenarios.yaml",
      "data/report_trait_values.csv",   # trait values listed in 0021
      "data/reference_profiles.csv",   # cut-offs quoted in 0023
      fs::path(tars$mapsdm$store, "objects", "sdm_tables"),   # species tables, from 030
      fs::path(tars$zone$store, "objects", c("zone_thresholds", "zone_species", "zone_area")),   # from 040
      fs::path(tars$mapsdm$store, "objects", "vuln_sdm_tbl"),   # mapped species, from 030 (used in 0030)
      fs::path(tars$coin_build$store, "objects", c("results_all_animal", "results_all_plant")),   # all scores, from 020 (species profiles in 0040)
      # number of no-go species, from 040 (used in 0030)
      Sys.glob(fs::path_norm(fs::path(tars$mapsdm$store, "..",
                                      yaml::read_yaml("settings/scenarios.yaml")$zoning$out_folder,
                                      "tif", "no_go_count_*.tif"))),
      # EPBC-only zones, from 050 (used in 0030)
      fs::path_norm(fs::path(tars$mapsdm$store, "..",
                             paste0(yaml::read_yaml("settings/scenarios.yaml")$zoning$out_folder, "_epbc"),
                             c("epbc_zone_area.csv", "epbc_zone_species.csv"))),
      fs::path(tars$coin_prep$store, "objects", c("imeta_a", "imeta_p", "coin_a", "coin_p", "rd_animal", "rd_plant")),
      fs::path(tars$Pressure$regcont$store, "objects", "pressure"),   # its time stamp dates the Red List in 0022
      fs::path(tars$envPIA$setup$store, "objects", c("vector", "sa_state")),   # pilot area map
      # plant trait imputation, from the Trait_impute project (used in 0060)
      file.path("/mnt/envshare/dev/out/Trait_impute/_targets",
                c("method_choice/objects/pick_method_exp", "impute_traits/objects/exp_impute",
                  "impute_exp/objects/impute_combined_cat_exp", "impute_exp/objects/impute_combined_num_exp")),
      targets::tar_read(imeta_path, store = tars$coin_prep$store)   # ExposureTraits.xlsx
      # TODO: add every other RiskMap/Exposure result that the sections read, e.g.
      # , fs::path(tars$<script>$store, "objects", "<target>")
    )
  ),
  
  ## render --------
  
  ### html --------
  
  report_html_directory = 
    fs::dir_create(fs::path(tars$report$store, "compiled_html")), # the directory needs to exist or format = "file" on render_with_deps will fail
  
  tar_target(report,
             envTargets::render_with_deps(input_directory = "report",
                                          deps = file_deps |> unlist() |> unname(),
                                          # extra dots as run from inside /report
                                          output_dir = fs::path("..", report_html_directory)
             ),
             format = "file"
  ),
  
  ### docx -------
  # tar_target(report_docx_directory,
  #            fs::dir_create(fs::path(tars$report$store, "compiled_docx"))
  #            # the directory needs to exist or format = "file" on render_with_deps will fail
  # ),
  # 
  # tar_target(report_docx,
  #            {
  #              report # ADDED: wait for the html, as both renders write report/_main.Rmd
  #              
  #              envTargets::render_with_deps(
  #                input_directory = "report",
  #                deps = file_deps |> unlist() |> unname(),
  #                # extra dots as run from inside /report
  #                output_dir = fs::path("..", report_docx_directory), 
  #                output_format = 
  #                  bookdown::word_document2(toc = FALSE,
  #                                           reference_docx = here::here("common", "Styles.docx"),
  #                                           fig_caption = TRUE,
  #                                           # CHANGED: the DEW heading styles number themselves
  #                                           number_sections = FALSE,
  #                                           # keep Figure 3.1, not Figure 1
  #                                           global_numbering = FALSE,
  #                                           pandoc_args = paste0("--lua-filter=",
  #                                                                here::here("common", "dew_docx.lua")))
  #              )
  #            },
  #            format = "file"
  # )
)
