R         ?= R --vanilla
RSCRIPT   ?= Rscript --vanilla
RCMDBATCH ?= R CMD BATCH --vanilla

.DELETE_ON_ERROR:

CRAN     ?= https://cran.rstudio.com
REPOS    := "options(repos=c(CRAN='$(CRAN)'))"

PKG_ROOT    = .
PKG_VERSION = $(shell awk '/^Version:/{print $$2}' $(PKG_ROOT)/DESCRIPTION)
PKG_NAME    = $(shell awk '/^Package:/{print $$2}' $(PKG_ROOT)/DESCRIPTION)
BOOTSTRAP_R_PACKAGES = pak devtools roxygen2 readxl usethis covr

# General Package Dependencies
SRC       = $(wildcard $(PKG_ROOT)/src/*.cpp)
RFILES    = $(wildcard $(PKG_ROOT)/R/*.R)
TESTS     = $(wildcard $(PKG_ROOT)/tests/*.R)
MANPAGES  = $(wildcard $(PKG_ROOT)/man/*.Rd)
INSTFILES = $(shell find $(PKG_ROOT)/inst -type f 2>/dev/null)

# Targets
#
## Vignettes
VIGNETTES = $(wildcard $(PKG_ROOT)/vignettes/*.Rmd)
ARTICLES  = $(wildcard $(PKG_ROOT)/vignettes/articles/*.Rmd)
VIGNETTE_SRCS = $(wildcard $(PKG_ROOT)/vignettes/*.bib)

## Data targets
DATATARGETS  = $(PKG_ROOT)/data/lo2013.rda\
							 $(PKG_ROOT)/data/gemelli1990.rda\
							 $(PKG_ROOT)/data/nhlbi_bp_norms.rda\
							 $(PKG_ROOT)/data/flynn2017.rda\
							 $(PKG_ROOT)/data/bp_parameters.rda\
							 $(PKG_ROOT)/R/sysdata.rda

## sysdata sources
SYSDATA_SRCS  = $(PKG_ROOT)/data-raw/cdc2000/bmiagerev.csv\
								$(PKG_ROOT)/data-raw/cdc2000/hcageinf.csv\
								$(PKG_ROOT)/data-raw/cdc2000/lenageinf.csv\
								$(PKG_ROOT)/data-raw/cdc2000/statage.csv\
								$(PKG_ROOT)/data-raw/cdc2000/wtage.csv\
								$(PKG_ROOT)/data-raw/cdc2000/wtageinf.csv\
								$(PKG_ROOT)/data-raw/cdc2000/wtleninf.csv\
								$(PKG_ROOT)/data-raw/cdc2000/wtstat.csv\
								$(PKG_ROOT)/data-raw/who/wfa-girls-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/wfa-girls-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/wfa-boys-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/wfa-boys-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/lhfa-girls-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/lhfa-girls-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/lhfa-boys-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/lhfa-boys-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/wfl-girls-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/wfh-girls-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/wfl-girls-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/wfh-girls-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/wfl-boys-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/wfh-boys-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/wfl-boys-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/wfh-boys-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-girls-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-girls-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-boys-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-boys-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/hfa-girls-5-19-zscores.xlsx\
								$(PKG_ROOT)/data-raw/who/hfa-boys-5-19-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/hfa-girls-5-19-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/hfa-boys-5-19-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-girls-5-19-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-boys-5-19-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-girls-5-19-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/bfa-boys-5-19-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/wfa-girls-5-19-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/wfa-boys-5-19-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/wfa-girls-5-19-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/wfa-boys-5-19-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/hcfa-boys-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/hcfa-boys-zscore.xlsx\
								$(PKG_ROOT)/data-raw/who/hcfa-girls-percentiles.xlsx\
								$(PKG_ROOT)/data-raw/who/hcfa-girls-zscore.xlsx

################################################################################
# Recipes

.PHONY: all deps check check-as-cran install uninstall shiny site covr clean

all: $(PKG_NAME)_$(PKG_VERSION).tar.gz

deps: .install_dev_deps.Rout

$(PKG_NAME)_$(PKG_VERSION).tar.gz: .install_dev_deps.Rout .document.Rout $(VIGNETTES) $(ARTICLES) $(VIGNETTE_SRCS) $(TESTS) $(DATATARGETS) $(INSTFILES) $(SRC) $(MANPAGES) $(PKG_ROOT)/DESCRIPTION $(PKG_ROOT)/NAMESPACE
	$(R) CMD build --md5 $(build-options) $(PKG_ROOT)

.install_dev_deps.Rout : $(PKG_ROOT)/DESCRIPTION
	$(RSCRIPT) --quiet -e $(REPOS) \
	  -e "options(warn=2)" \
	  -e "pkgs <- strsplit('$(BOOTSTRAP_R_PACKAGES)', ' ', fixed = TRUE)[[1]]" \
	  -e "missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]" \
	  -e "if (length(missing)) install.packages(missing)" \
	  -e "pak::local_install_dev_deps(root = '$(PKG_ROOT)')" \
	  > install_dev_deps.Rout 2>&1
	mv install_dev_deps.Rout $@

.document.Rout: $(SRC) $(RFILES) $(DATATARGETS) $(PKG_ROOT)/DESCRIPTION $(PKG_ROOT)/README.md | .install_dev_deps.Rout
	$(RSCRIPT) --quiet -e "options(warn = 2)" \
		-e "devtools::document('$(PKG_ROOT)')"
	@touch $@

README.md: README.Rmd | .install_dev_deps.Rout
	$(RSCRIPT) --quiet -e "options(warn = 2)" \
		-e "knitr::knit('$(PKG_ROOT)/$<', output = '$@')"


################################################################################
# Data Sets
#
$(PKG_ROOT)/data/nhlbi_bp_norms.rda : data-raw/nhlbi_bp_norms.R data-raw/nhlbi_bp_norms_boys.csv data-raw/nhlbi_bp_norms_girls.csv | .install_dev_deps.Rout
	$(RCMDBATCH) $<

$(PKG_ROOT)/data/flynn2017.rda : data-raw/flynn2017.R data-raw/flynn2017_bp_boys.dat data-raw/flynn2017_bp_girls.dat | .install_dev_deps.Rout
	$(RCMDBATCH) $<

$(PKG_ROOT)/data/lo2013.rda : data-raw/lo2013.R data-raw/lo2013_bp_weight_height_bmi.txt | .install_dev_deps.Rout
	$(RCMDBATCH) $<

$(PKG_ROOT)/data/gemelli1990.rda : data-raw/gemelli1990.R data-raw/gemelli1990_female.csv data-raw/gemelli1990_male.csv | .install_dev_deps.Rout
	$(RCMDBATCH) $<

$(PKG_ROOT)/data/bp_parameters.rda : data-raw/gaussian_parameters.R R/est_norm.R data/gemelli1990.rda  data/nhlbi_bp_norms.rda data/lo2013.rda data/flynn2017.rda | .install_dev_deps.Rout
	$(RCMDBATCH) $<

$(PKG_ROOT)/R/sysdata.rda : data-raw/sysdata.R $(SYSDATA_SRCS) | .install_dev_deps.Rout
	$(RCMDBATCH) $<

################################################################################
# Other Recipes for checking the package, (un)installing, and cleaning the
# working directory.
#
covr-report-tests.html : .install_dev_deps.Rout $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(R) --quiet -e 'x <- covr::package_coverage(type = c("tests"), function_exclusions = c("plot\\\\."), line_exclusions = list("R/pedbp-defunct.R", "R/zzz.R"))'\
		-e 'covr::report(x, file = "covr-report-tests.html")'

covr-report-vignettes.html : .install_dev_deps.Rout $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(R) --quiet -e 'x <- covr::package_coverage(type = c("vignettes"), line_exclusions = list("R/pedbp-defunct.R", "R/zzz.R"))'\
		-e 'covr::report(x, file = "covr-report-vignettes.html")'

covr-report-examples.html : .install_dev_deps.Rout $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(R) --quiet -e 'x <- covr::package_coverage(type = c("examples"), line_exclusions = list("R/pedbp-defunct.R", "R/zzz.R"))'\
		-e 'covr::report(x, file = "covr-report-examples.html")'

covr : covr-report-tests.html covr-report-vignettes.html covr-report-examples.html


check: $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(R) CMD check $(PKG_NAME)_$(PKG_VERSION).tar.gz

check-as-cran: $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(R) CMD check --as-cran $(PKG_NAME)_$(PKG_VERSION).tar.gz

install: $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(R) CMD INSTALL $(PKG_NAME)_$(PKG_VERSION).tar.gz

uninstall :
	$(R) --quiet -e "try(remove.packages('$(PKG_NAME)'), silent = TRUE)"

shiny: .install_dev_deps.Rout install
	$(R) -e "shiny::runApp(normalizePath(system.file('shinyapps', 'pedbp', package = 'pedbp')), port = 4492)"

site: .install_dev_deps.Rout $(ARTICLES) $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(R) --quiet \
	  -e "if (!requireNamespace('pkgdown', quietly=TRUE)) \
	       install.packages('pkgdown', repos='$(CRAN)')" \
		-e "pkgdown::build_site()"

clean:
	$(RM) $(PKG_NAME)_$(PKG_VERSION).tar.gz
	$(RM) -r $(PKG_NAME).Rcheck
	$(RM) .*.Rout
	$(RM) *.Rout
	$(RM) *.html
	$(RM) vignettes/*.html
	$(RM) vignettes/articles/*.html
	$(RM) src/*.o
	$(RM) src/*.so
	$(RM) -r docs
	$(RM) -r lib
