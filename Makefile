# Optional Python tooling for cl-weather. Use the existing Python 3 installation.
SHELL := /bin/bash
.SHELLFLAGS := -eu -o pipefail -c
.DEFAULT_GOAL := help
.DELETE_ON_ERROR:

PYTHON ?= python3
COPERNICUS_VENV ?= local/copernicus
COPERNICUS_REQUIREMENTS ?= tools/requirements-copernicus.txt
COPERNICUS_PYTHON = $(COPERNICUS_VENV)/bin/python

.PHONY: help install-copernicus check-copernicus test-copernicus

help:
	@printf '%s\n' \
	  'make install-copernicus   Install the Toolbox into cl-weather/local/copernicus.' \
	  'make check-copernicus     Check the Toolbox and native GRIB dependencies; no login or downloads.' \
	  'make test-copernicus      Run offline current conversion tests.' \
	  '' \
	  'Overrides: PYTHON, COPERNICUS_VENV, COPERNICUS_REQUIREMENTS.'

# Use the existing Python 3 interpreter; keep packages out of the system environment.
# Installation is explicit; the default target only displays help.
install-copernicus:
	@test -x "$(COPERNICUS_PYTHON)" || "$(PYTHON)" -m venv "$(COPERNICUS_VENV)"
	"$(COPERNICUS_PYTHON)" -m pip install -r "$(COPERNICUS_REQUIREMENTS)"
	@printf 'Set BITSAILOR_COPERNICUS_PYTHON=%s for the Bitsailor service.\n' "$(abspath $(COPERNICUS_PYTHON))"
	@printf '%s\n' 'Supply COPERNICUSMARINE_SERVICE_USERNAME and COPERNICUSMARINE_SERVICE_PASSWORD in the service environment.'

check-copernicus:
	"$(COPERNICUS_PYTHON)" -c 'import copernicusmarine, xarray, numpy, ctypes, ctypes.util; ctypes.CDLL(ctypes.util.find_library("eccodes") or "libeccodes.so"); print("Copernicus Toolbox and libraries available")'
	@command -v grib_get >/dev/null

test-copernicus: check-copernicus
	PYTHONDONTWRITEBYTECODE=1 "$(COPERNICUS_PYTHON)" tests/copernicus-converter-tests.py

