#!/bin/bash
# Prep the build environment
set -ex
set -euo pipefail

# Grab the mill build tool
wget -q https://repo1.maven.org/maven2/com/lihaoyi/mill-dist/1.1.10/mill-dist-1.1.10-mill.sh -O mill
chmod +x mill
