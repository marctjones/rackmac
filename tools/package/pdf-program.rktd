;; The released program that reads PDF files (docs/PDF.md), one row for each system it is there for:
;;   (macosx aarch64 "https://github.com/…/excise-pages-3.36.0-macos-arm64.zip" "its SHA-256, as 64 hexadecimal digits")
;; The system is as (system-type 'os) and (system-type 'arch) say it. Without a row a package is made without the program, and shows no PDF files.
;; Trial programs do not go in here. The sums are those of the release's SHA256SUMS.
((macosx aarch64 "https://github.com/marctjones/excise/releases/download/v3.36.0/excise-pages-3.36.0-macos-arm64.zip"
  "63593a5a355cbe028f71b72ef7ac7fa71199e08e37d45270c0fa8db3f5001a75")
 (windows x86_64 "https://github.com/marctjones/excise/releases/download/v3.36.0/excise-pages-3.36.0-win-x64.zip"
  "799959bace30350ee949c05a0ed405ad02c681d22278c01d9e72ab6921c6ba6a")
 (unix x86_64 "https://github.com/marctjones/excise/releases/download/v3.36.0/excise-pages-3.36.0-linux-x64.tar.gz"
  "ef5afb377e7975da5d5bad1ad20726f2cbfe22553e51a8001dbfc277b8109245")
 (unix aarch64 "https://github.com/marctjones/excise/releases/download/v3.36.0/excise-pages-3.36.0-linux-arm64.tar.gz"
  "2c1db112f2b811fd9daf282c7e5c668db54d6290b797efd2d624d3fa8df228df"))
