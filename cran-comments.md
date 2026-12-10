## Test environments
* Local R installation (4.6.0)
* GitHub Actions: matrix on Windows, macOS, and Ubuntu (see `.github/workflows/R-CMD-check.yaml`)
* R-hub: optional platform matrix via `.github/workflows/rhub.yaml`
* win-builder (devel)



## Submission comments

- Security fix: strings in chart options were executed as JavaScript, new CRAN release and upversion is quite urgent.
- Fixed the "Package dependency requirements should not be duplicated." note.