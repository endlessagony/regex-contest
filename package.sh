#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
rm -rf test_bins test_bins.tar.gz
mkdir -p test_bins
g++ -std=c++17 -O2 -pipe -static -s regex_matcher.cpp -o test_bins/regex_matcher
tar -czf test_bins.tar.gz -C test_bins regex_matcher
