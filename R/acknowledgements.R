# Credits shown at the foot of the page. Keep in step with the
# "Authors and acknowledgements" section of README.md.

#' Collapsible authors and acknowledgements for the footer
acknowledgements <- function() {
  # The RSE Group uses this DOI to track acknowledgements of its work.
  rse_doi <- "https://doi.org/10.5281/zenodo.10638989"
  htmltools::tags$details(
    id = "acknowledgements",
    class = "small text-secondary mx-auto mb-3",
    style = "max-width: 48rem;",
    htmltools::tags$summary(class = "text-center",
                            "Authors and acknowledgements"),
    htmltools::p(
      class = "mt-2",
      "This app was co-developed by Xiaoran Lai, Zhulin Yin and Christina Yap.",
      "The current version was developed by Xiaoran Lai, building on an initial",
      "version developed by Zhulin Yin and Christina Yap with software",
      "development support from the Research Software Engineering (RSE) Group",
      "at The Institute of Cancer Research."
    ),
    htmltools::p(
      "We gratefully acknowledge the Research Software Engineering (RSE) Group",
      "at The Institute of Cancer Research",
      htmltools::HTML(paste0("(", htmltools::a(
        rse_doi, href = rse_doi, target = "_blank", rel = "noopener"
      ), "),")),
      "in particular Yi Chen (a member of the team at the time), for their work",
      "on the prototype. We also thank Ken Cheung and Shing Lee (Department of",
      "Biostatistics, Columbia University Mailman School of Public Health, New",
      "York City, New York, USA) for their involvement in the inception of the",
      "app."
    ),
    htmltools::p(
      "Xiaoran Lai, NIHR Development and Skills Enhancement Award",
      "(NIHR500663), is funded by the National Institute for Health and Care",
      "Research (NIHR) for this research project. The views expressed are",
      "those of the author(s) and not necessarily those of the NIHR or the",
      "Department of Health and Social Care."
    ),
    htmltools::p(
      "The manuscript describing DTP-TITE has not yet been published. The",
      "citation will be added here when it is available."
    )
  )
}
