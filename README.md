# Visualizing European Social Survey Data

An R exercise exploring immigration-attitude responses in European Social Survey Round 7 and building a diverging stacked bar chart, following [Dimiter Toshkov's ESS visualization tutorial](https://dimiter.eu/Visualizations_files/ESS/Visualizing_ESS_data.html).

## Requirements

R and the packages used by the script (`haven`, `labelled`, `questionr`, `plyr`, `extrafont`, `sysfonts`, `showtext`, and `png`). The script installs these packages when it runs.

## Local Configuration

Copy `.Renviron.example` to `.Renviron` and replace the placeholder with your ESS user ID. `.Renviron` is ignored by Git and must not be committed.

Run the script from the repository root so the relative flag and output paths resolve:

```sh
Rscript visualization_exercise.R
```

The chart is written to `output/immigration-attitudes.pdf`. The R and package versions from that run are recorded in `output/session-info.txt`.

## Credits

- Tutorial: Dimiter Toshkov, [Visualizing Data from the European Social Survey with R](https://dimiter.eu/Visualizations_files/ESS/Visualizing_ESS_data.html).
- Image-placement helper: adapted from Marc in the box, [Stack Overflow answer 56018973](https://stackoverflow.com/a/56018973), licensed CC BY-SA 4.0.
- Albania flag image: [FlagCDN](https://flagcdn.com/w320/al.png), a Flagpedia service; Flagpedia notes that its flags are based on vector files from [Wikimedia Commons](https://commons.wikimedia.org/wiki/Category:SVG_flags_by_country).