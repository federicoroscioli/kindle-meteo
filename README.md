# kindle-meteo

A daily weather image (600 x 800, greyscale) for an old Kindle.
`code/01_meteo_image.R` downloads the forecast and draws it; a GitHub job runs it
every morning and saves the result in the branch `immagine`.

Weather data by [Open-Meteo.com](https://open-meteo.com/) (CC BY 4.0).
