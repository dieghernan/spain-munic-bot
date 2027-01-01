---
layout: default
title: spain-munic-bot
social_image: https://dieghernan.github.io/spain-munic-bot/assets/img/social-preview.jpg
social_image_alt: spain-munic-bot. Spanish municipalities, building by building.
  Map of Málaga buildings colored by construction period on a black background.
social_image_width: 1200
social_image_height: 630
social_image_type: image/jpeg
subtitle: Maps of Spanish municipalities generated with R
show_sidetoc: true
excerpt: An archive of R-generated maps of buildings and urban growth in Spanish municipalities. Automated posting is disabled.
project_links:
    - url: https://github.com/dieghernan/spain-munic-bot/
      icon: bi bi-github
      label: View on GitHub
---

## About the project

<div markdown="1" class="badges">
[![Site deployment](https://github.com/dieghernan/spain-munic-bot/actions/workflows/build-chulapa2-gh-pages.yml/badge.svg){: width="275" height="20"}](https://github.com/dieghernan/spain-munic-bot/actions/workflows/build-chulapa2-gh-pages.yml)
![progress](https://img.shields.io/badge/dynamic/json?label=progress&query=progress&url=https://dieghernan.github.io/spain-munic-bot/assets/lasttweet.json){: width="110" height="20"}
![last-visited](https://img.shields.io/badge/dynamic/json?label=last%20visited&query=lastseen&url=https://dieghernan.github.io/spain-munic-bot/assets/lasttweet.json&style=social){: width="197" height="20"}
![last-tweet](https://img.shields.io/badge/dynamic/json?label=last%20tweet&query=lasttweet&url=https://dieghernan.github.io/spain-munic-bot/assets/lasttweet.json&style=social&logo=twitter){: width="217" height="20"}
[![ko-fi](https://img.shields.io/badge/buy%20me%20a%20coffee-donate-yellow.svg){: width="146" height="20"}](https://ko-fi.com/dieghernan)
</div>

<div class="text-center my-5">
<a href="https://x.com/spainmunic" class="btn btn-outline theme-primary"><i class="bi bi-twitter-x me-1" aria-hidden="true"></i>@spainmunic on X</a>
</div>

This project generated maps of buildings in Spanish municipalities, inspired
by Dominic Royé’s [urban-growth visualizations](https://dominicroye.github.io/blog/visualize-urban-growth/).

**Automated posting is disabled.** The last public output record is dated
May 17, 2022.
{: .callout-important role="note" aria-label="Important"}

## Buildings

Example: buildings in Málaga grouped by construction period.

[![Buildings in Málaga colored by construction period, with a locator map of Spain.]({{ '/assets/img/sample-small.png' | relative_url }}){: width="1400" height="1400"}]({{ '/assets/img/sample.png' | relative_url }}){: data-photoswipe="image"}

## Project journey

[![Map of municipalities visited by the bot: 7,536 of 7,608, or 99.05%, in the saved project record.]({{ '/assets/img/journey-small.webp' | relative_url }}){: width="800" height="800" loading="lazy"}]({{ '/assets/img/journey.png' | relative_url }}){: data-photoswipe="image"}

Browse the [generated-map records](https://github.com/dieghernan/spain-munic-bot/blob/main/assets/datalog.csv).

## **R** packages

Core packages used in the project are:

-   [**CatastRo**](https://ropenspain.github.io/CatastRo/) for the buildings.
-   [**mapSpain**](https://ropenspain.github.io/mapSpain/) for the location of the
    municipalities.
-   [**ggplot2**](https://ggplot2.tidyverse.org/) for plotting.
-   [**rtweet**](https://github.com/ropensci-archive/rtweet) for posting.

Other packages include **sf**, **dplyr** and supporting tools.

The project uses **renv** to record its **R** package dependencies. External data
services and publishing APIs may have changed since the maps were generated.

## Credits

-   Based on

    -   [italiancomuni](https://twitter.com/italiancomuni), by
        [@espinielli](https://github.com/espinielli).

-   Automation:

    -   **GitHub Actions** based on [@espinielli](https://github.com/espinielli)'s
        [GitHub Repo](https://github.com/espinielli/italian-comuni-bot).

-   Sources:

    -   [**mapSpain**](https://ropenspain.github.io/mapSpain/) for municipal geography.
    -   [**CatastRo**](https://ropenspain.github.io/CatastRo/) for the buildings.

## Original execution workflow

The original entry point is shown below. It invokes the map-generation and
Twitter publishing code. Review its configuration, dependencies and API
credentials before running it. The command can publish posts.

    $ Rscript R/trigger.R

The entry point attempts to run R/01_create_map.R three times per invocation.
Each successful run can publish a map and update the local log.
