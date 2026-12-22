# justfile
# ::rtemis::
# 2026- EDG rtemis.org

pkg := `awk '/^Package:/{print $2; exit}' DESCRIPTION`
r := env("R", "R")
rscript := env("RSCRIPT", "Rscript")
tarball_glob := pkg + "_*.tar.gz"

# List available recipes
default:
    @just --list

_msg msg:
    @printf '\033[38;2;108;163;160m[%s] %s\033[0m\n' "$(date '+%Y-%m-%d %H:%M:%S')" "{{msg}}"

# Format R code with air CLI (if available)
format:
    @just _msg "─── Formatting {{pkg}} package... ───"
    @if command -v air >/dev/null 2>&1; then \
        air format .; \
    else \
        echo "   Note: 'air' CLI not found — skipping R code formatting."; \
    fi
    @just _msg "Done"

# Generate roxygen2 documentation
document: format
    @just _msg "─── Documenting {{pkg}} package... ───"
    {{rscript}} -e "roxygen2::roxygenize()"
    @just _msg "Done"

# Check that each man/*.Rd file has \value and \examples sections
check-rd:
    @just _msg "─── Checking Rd sections for {{pkg}}... ───"
    tools/check-rd-sections.sh man
    @just _msg "Done"

# Like check-rd but also enforces \keyword{internal} docs (data/package stay exempt)
check-rd-all:
    @just _msg "─── Checking Rd sections (incl. internal) for {{pkg}}... ───"
    tools/check-rd-sections.sh -internal man
    @just _msg "Done"

# Builds the source tarball in a temporary directory and removes the directory.
# Document, build, and install the package
install: document
    @just _msg "─── Installing {{pkg}} package... ───"
    tmp="$(mktemp -d)" && cd "$tmp" && {{r}} CMD build --no-build-vignettes --no-manual "{{justfile_directory()}}" && {{r}} CMD INSTALL {{tarball_glob}}; status=$?; rm -rf "$tmp"; exit $status
    @just _msg "Done"

# Install and update the dependencies of the package with pak
deps:
    @just _msg "─── Installing the dependencies of {{pkg}}... ───"
    {{rscript}} -e "pak::local_install_deps(upgrade = TRUE)"
    @just _msg "Done"

# Run testthat::test_local(stop_on_failure = TRUE)
test:
    @just _msg "─── Running testthat tests for {{pkg}}... ───"
    {{rscript}} -e "testthat::test_local(stop_on_failure = TRUE)"
    @just _msg "Done"

# Check the prop_* factory signatures against the rule in rtemis-skills
check-rule rule="~/Skills/rtemis-skills/R/prop-factories.md":
    @just _msg "─── Checking factory signatures against the rule... ───"
    RTEMIS_PROP_RULE={{rule}} {{rscript}} -e "testthat::test_local(filter = 'prop_factory_grammar', stop_on_failure = TRUE)"
    @just _msg "Done"

# Measure local test coverage, including tests skipped on CRAN
coverage-local output="coverage/local":
    {{rscript}} tools/coverage-local.R {{quote(output)}}

# Build the source tarball
build: clean
    @just _msg "─── Building {{pkg}} package... ───"
    {{r}} CMD build .
    @just _msg "Done"

# Run R CMD check on the built tarball (pass extra flags, e.g. `just check --as-cran`)
check *flags: build
    @just _msg "─── Running R CMD check {{flags}} on {{pkg}}... ───"
    {{r}} CMD check {{tarball_glob}} {{flags}}
    rm -f {{tarball_glob}}
    @just _msg "Done"

# Run R CMD check --as-cran
check-cran: (check "--as-cran")

# Run R CMD check --as-cran --no-tests
check-cran-no-tests: (check "--as-cran" "--no-tests")

# Check URLs in package documentation with urlchecker
urls:
    @just _msg "─── Checking URLs for {{pkg}}... ───"
    {{rscript}} -e "urlchecker::url_check()"
    @just _msg "Done"

# Build package manual (PDF)
manual:
    @just _msg "─── Building manual for {{pkg}}... ───"
    {{r}} CMD Rd2pdf . --output={{pkg}}.pdf
    @just _msg "Done"

# Build pkgdown site
site:
    @just _msg "─── Building pkgdown site for {{pkg}}... ───"
    {{rscript}} -e "pkgdown::build_site()"
    @just _msg "Done"

# Run rhub checks across CRAN platforms
rhub-check:
    @just _msg "─── Running rhub checks for {{pkg}}... ───"
    {{rscript}} -e "rhub::rhub_check(platforms = c('linux', 'macos-arm64', 'windows'))"
    @just _msg "Done"

# Run reverse dependency checks
revdep:
    @just _msg "─── Running reverse dependency checks for {{pkg}}... ───"
    {{rscript}} -e "revdepcheck::revdep_reset()"
    {{rscript}} -e "revdepcheck::revdep_check(num_workers = 6)"
    @just _msg "Done"

# Remove tarballs and .Rcheck output
clean:
    @just _msg "─── Cleaning build artifacts... ───"
    rm -rf {{pkg}}.Rcheck
    rm -f {{tarball_glob}}
    @just _msg "Done"
