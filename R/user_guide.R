# User guide: bilingual PDF manuals served as static files from www/guide.
# The dialog offers, for each language, "View" (opens the PDF in a new browser
# tab) and "Download" (saves the PDF). Files are plain static assets, so the
# app keeps working if they are missing; the dialog then says so.

GUIDE_DIR <- "guide"
GUIDE_FILES <- list(
  list(key = "en", lang = "en", dir = "ltr", title = "User guide (English)",
       desc = "Step-by-step instructions with screenshots: data entry, Standard and Advanced analysis, exports.",
       view = "View", download = "Download PDF",
       file = "LC50_Analyzer_User_Guide_EN.pdf"),
  list(key = "ar", lang = "ar", dir = "rtl", title = "\u062f\u0644\u064a\u0644 \u0627\u0644\u0627\u0633\u062a\u062e\u062f\u0627\u0645 (\u0639\u0631\u0628\u064a)",
       desc = "\u0634\u0631\u062d \u062e\u0637\u0648\u0629 \u0628\u062e\u0637\u0648\u0629 \u0628\u0627\u0644\u0635\u0648\u0631: \u0625\u062f\u062e\u0627\u0644 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a\u060c \u0627\u0644\u062a\u062d\u0644\u064a\u0644 \u0627\u0644\u0642\u064a\u0627\u0633\u064a \u0648\u0627\u0644\u0645\u062a\u0642\u062f\u0645\u060c \u0648\u062a\u0635\u062f\u064a\u0631 \u0627\u0644\u0646\u062a\u0627\u0626\u062c.",
       view = "\u0639\u0631\u0636", download = "\u062a\u062d\u0645\u064a\u0644 PDF",
       file = "LC50_Analyzer_User_Guide_AR.pdf")
)

guide_path <- function(g, root = app_root()) file.path(root, "www", GUIDE_DIR, g$file)
guide_href <- function(g) paste(GUIDE_DIR, g$file, sep = "/")

guide_item <- function(g, root = app_root()) {
  div <- htmltools::div; tags <- htmltools::tags
  ok <- file.exists(guide_path(g, root))
  size <- if (ok) sprintf("PDF, %.1f MB", file.size(guide_path(g, root)) / 1024^2) else "Not available on this server"
  div(class = "lc-guide-item", id = paste0("guide-", g$key), lang = g$lang, dir = g$dir,
      div(class = "lc-ex-text",
          div(class = "lc-ex-title", g$title),
          div(class = "lc-ex-desc", g$desc),
          div(class = "lc-ex-detail", dir = "ltr", size)),
      if (ok) div(class = "lc-ex-actions",
        tags$a(id = paste0("guide-view-", g$key), class = "btn btn-tool", href = guide_href(g),
               target = "_blank", rel = "noopener", g$view),
        tags$a(id = paste0("guide-dl-", g$key), class = "btn btn-primary btn-sm", href = guide_href(g),
               download = g$file, g$download)))
}

guide_dialog <- function(root = app_root()) {
  div <- htmltools::div
  shiny::modalDialog(title = "User guide", size = "l", easyClose = TRUE,
    div(class = "lc-help", "View opens the guide in a new browser tab; Download saves the PDF to your computer."),
    lapply(GUIDE_FILES, guide_item, root = root),
    footer = shiny::modalButton("Close"))
}
