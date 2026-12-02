# fft: one tree, fanned into fast-and-frugal trees. "make" = help.
SHELL := bash
.SILENT:

Moot ?= $(HOME)/gits/moot
File ?= $(Moot)/optimize/misc/auto93.csv
# Runs the experiment: pypy3 if there is one (faster, same scores).
Py   ?= $(shell command -v pypy3 || echo python3)

help: ## show this help
	grep -E '^[a-z_.%]+:.*##' Makefile | sed 's/:.*## /\t/'

install: ## luajit + matplotlib if missing (brew or apt), and moot into Moot=
	command -v python3 >/dev/null || { echo "no python3"; exit 1; }
	command -v luajit >/dev/null || { \
	  if command -v brew >/dev/null; then brew install luajit; \
	  elif command -v apt-get >/dev/null; then sudo apt-get install -y luajit; \
	  else echo "install luajit by hand"; exit 1; fi; }
	python3 -c 'import matplotlib' 2>/dev/null || \
	  python3 -m pip install --user matplotlib
	if [ -d $(Moot) ]; then echo "have $(Moot)"; \
	else git clone --depth 1 https://github.com/timm/moot $(Moot); fi

demo: ## grow a tree on File=, fan it into FFTs, show the best
	[ -f $(File) ] || { echo "no $(File): make install"; exit 1; }
	python3 -B fft.py --file=$(File)

fft_vs_balsa.pdf: fft_vs_balsa.py fft_vs_balsa.lua fft.py lib/balsa.lua lib/stats.py ## rerun FFT vs balsa on 62 moot sets, redraw
	[ -d $(Moot)/optimize ] || { echo "no $(Moot): make install"; exit 1; }
	command -v luajit >/dev/null || { echo "no luajit"; exit 1; }
	python3 -c 'import matplotlib' 2>/dev/null || { echo "no matplotlib"; exit 1; }
	echo "expected runtime: about 50 seconds (one core)"
	read -p "control-c to abort, return to continue " _
	MOOT=$(Moot) $(Py) -B fft_vs_balsa.py --run
	python3 -B fft_vs_balsa.py --plot

replot: ## redraw fft_vs_balsa.pdf from fft_vs_balsa.json, no rerun
	python3 -B fft_vs_balsa.py --plot

%.pdf: %.py ## pretty-print any .py: colour, 3 columns, landscape (needs a2ps)
	a2ps -q -3 -r --prologue=color --pretty-print=python --line-numbers=1 \
	  --borders=no -M letter --header="" -o - $< | ps2pdf - $@
	echo $@
