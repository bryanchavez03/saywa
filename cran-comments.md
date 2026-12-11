## Resubmission

This is a resubmission. In this version I have:

* Replaced a Unicode minus sign in the documentation that broke the PDF manual.
* Fixed the URL field in DESCRIPTION.
* Reworded the Description to avoid technical abbreviations.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes for the reviewer

* Functions that download data (INEI boundaries, OpenStreetMap, Esri and
  Sentinel-2 imagery, NOAA, Open-Meteo, NASA POWER) fail gracefully with an
  informative message when the service is unreachable. Their examples are in
  `\dontrun{}` because they need internet access.
* The documentation is mostly in Spanish, the language of the users
  (agronomy students and researchers in Peru).
