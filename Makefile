.PHONY: restore download extract annotate analysis manuscript paper format lint test check ci-docker clean

restore:
	Rscript --vanilla -e 'if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv", repos = "https://cloud.r-project.org"); renv::load(project = getwd()); renv::restore(prompt = FALSE)'

download:
	mkdir -p data/archive && curl -L -H "X-Dataverse-key: $$DATAVERSE_API_TOKEN" -o data/archive/vandy.csv https://dataverse.harvard.edu/api/access/datafile/3654192
	curl -L -H "X-Dataverse-key: $$DATAVERSE_API_TOKEN" -o data/archive/vandy_2020_2025_data.tar.gz https://dataverse.harvard.edu/api/access/datafile/13898978
	tar -xzf data/archive/vandy_2020_2025_data.tar.gz -C data/archive

extract:
	Rscript --no-init-file R/01_extract_archive.R data/archive/vandy.csv data/archive/vandy_2020_2025.jsonl

annotate:
	cd llm && uv sync && uv run python annotate.py all --cap 30 --workers 6

analysis:
	Rscript scripts/99_run_all.R
	uv run --script scripts/08_local_slopes.py

manuscript: export PATH := $(if $(wildcard /Library/TeX/texbin/latexmk),/Library/TeX/texbin:)$(PATH)
manuscript:
	cd ms && latexmk -xelatex -interaction=nonstopmode -halt-on-error main.tex supplement.tex title-page.tex
	cd ms && latexmk -xelatex -interaction=nonstopmode -halt-on-error main.tex supplement.tex
	@! grep -E 'There were undefined references|There were undefined citations|multiply defined' ms/main.log ms/supplement.log

paper: analysis
	$(MAKE) manuscript

format:
	Rscript -e 'styler::style_dir("R"); styler::style_dir("scripts"); styler::style_dir("tests")'

lint:
	uvx black --check scripts/*.py && uvx isort --profile black --check scripts/*.py && uvx flake8 --max-line-length=88 scripts/*.py
	Rscript -e 'l <- unlist(lapply(c("R", "scripts", "tests"), lintr::lint_dir), recursive = FALSE); print(l); quit(status = as.integer(length(l) > 0))'
	cd llm && uvx black --check *.py && uvx isort --check --settings-path pyproject.toml *.py && uvx flake8 *.py

test: analysis
	Rscript -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'

check: paper lint test

ci-docker:
	docker run --rm -v "$(CURDIR):/project" -w /project \
		-v r_renv_cache:/root/.cache/R/renv \
		-e RENV_CONFIG_REPOS_OVERRIDE=https://packagemanager.posit.co/cran/latest \
		rocker/verse:4.6.0 bash -c "tlmgr install biber biblatex-apa csquotes babel-english titlesec fancyhdr latexmk fontspec booktabs siunitx float caption natbib xurl setspace adjustbox && make restore check"

clean:
	cd ms && latexmk -C main.tex supplement.tex title-page.tex
