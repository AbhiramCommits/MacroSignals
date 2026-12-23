SHELL := /bin/bash
R := Rscript

# SOURCE=real uses ALFRED and FRED data; SOURCE=fixture uses the synthetic test data
# and keeps its output under build/, away from the published results.
SOURCE ?= real
ifeq ($(SOURCE),fixture)
PARAMS := config/fixture.yml
RESULTS := build/fixture
REPORT := build/fixture/research_report.html
BOOK := build/fixture/MacroSignals_Desk.xlsx
else
PARAMS := config/params.yml
RESULTS := results
REPORT := reports/out/research_report.html
BOOK := excel/MacroSignals_Desk.xlsx
endif
DB := data/$(SOURCE).sqlite

.PHONY: deps ingest validate research look-ahead report excel test lint all clean

deps:
	$(R) scripts/install_deps.R

ingest:
	$(R) scripts/ingest.R --source $(SOURCE) --db $(DB) --params $(PARAMS)

validate:
	$(R) scripts/validate.R --db $(DB) --params $(PARAMS) --out $(RESULTS)/validation_summary.csv

research:
	$(R) scripts/run_research.R --db $(DB) --params $(PARAMS) --results $(RESULTS)

look-ahead:
	$(R) scripts/look_ahead.R --db $(DB) --params $(PARAMS) --results $(RESULTS)

report:
	$(R) scripts/render_report.R --db $(DB) --params $(PARAMS) --results $(RESULTS) --out $(REPORT)

excel:
	$(R) scripts/build_excel.R --db $(DB) --params $(PARAMS) --results $(RESULTS) --out $(BOOK)

test:
	$(R) -e 'testthat::test_dir("tests/testthat", reporter = "summary")'

lint:
	$(R) -e 'l <- lintr::lint_dir("R"); if (length(l) > 0) { print(l); quit(status = 1) } else { cat("lintr: clean\n") }'

all: deps ingest validate research look-ahead report excel

# Removes generated files. The FRED download cache in data/fred is kept.
clean:
	rm -f data/*.sqlite
	rm -rf build
	@echo "Removed the databases and fixture output."
