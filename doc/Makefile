FIGURES := all-aff-fr all-aff-en aff-compose-transl-then-rotate aff-compose-rotate-then-transl aff-compose
SVGS := $(addprefix build/,$(addsuffix .svg,$(FIGURES)))

.SECONDARY: $(addprefix build/,$(addsuffix .pdf,$(FIGURES)))
.PHONY: all svg
all: build/affine.pdf svg

svg: $(SVGS)

build:
ifeq ($(OS),Windows_NT)
	if not exist build mkdir build
else
	mkdir -p build
endif

build/affine.pdf: affine.tex formatter.tex piano-roll.tex $(wildcard figures/*.tex) | build
	latexmk -lualatex -halt-on-error -interaction=nonstopmode -outdir=build affine.tex

$(addprefix build/,$(addsuffix .pdf,$(FIGURES))): build/%.pdf: figures-svg.tex formatter.tex piano-roll.tex $(wildcard figures/*.tex) | build
	latexmk -lualatex -halt-on-error -interaction=nonstopmode -outdir=build -jobname=$* figures-svg.tex

build/%.svg: build/%.pdf
	pdftocairo -svg $< $@
