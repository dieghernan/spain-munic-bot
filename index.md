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

This project generated maps of buildings in Spanish municipalities, inspired
by Dominic Royé’s [urban-growth visualizations](https://dominicroye.github.io/blog/visualize-urban-growth/).

**Automated posting is disabled.** The bot mapped 7,536 of 7,608 municipalities
(99.05%). Its last post featured Porzuna, Ciudad Real, on
<time datetime="2022-05-17T10:34:30+02:00">May 17, 2022 at 10:34:30 CEST</time>.
{: .callout-important role="note" aria-label="Important"}

<div class="d-flex flex-wrap justify-content-center align-items-center gap-3 my-5">
  <a href="https://x.com/spainmunic" class="btn btn-outline theme-primary"><i class="bi bi-twitter-x me-1" aria-hidden="true"></i>@spainmunic on X</a>
  <a href="https://ko-fi.com/dieghernan" class="btn btn-outline theme-primary"><i class="bi bi-cup-hot me-1" aria-hidden="true"></i>Buy me a coffee on Ko-fi</a>
</div>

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

[![View the site deployment workflow on GitHub](https://github.com/dieghernan/spain-munic-bot/actions/workflows/build-chulapa2-gh-pages.yml/badge.svg){: .img-fluid width="275" height="20"}](https://github.com/dieghernan/spain-munic-bot/actions/workflows/build-chulapa2-gh-pages.yml){: .d-inline-block .py-2}
