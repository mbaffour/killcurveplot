# Run from the repository root. Only synthetic time series.
suppressPackageStartupMessages({
 library(shiny);library(tidyverse);library(ggpubr);library(scales);library(ggrepel)
 library(ggprism);library(svglite);library(jsonlite);library(patchwork)
})
env <- new.env(); app <- source("Lysis_Curve_App_v28.R",local=env)$value
d <- data.frame(Time=0:24)
for(i in 1:12) for(j in 1:3) d[[ncol(d)+1]] <- .4+i/50+sin((0:24+i/4)/5)/4+c(-.04,0,.08)[j]
names(d)[-1] <- rep(paste("Example series MOI",1:12),each=3)
testServer(app,{
 # Set inputs without rendering every hidden Shiny tab for each combination.
 priv <- environment(session$setInputs)$private
 S <- function(...) { x <- list(...); for(nm in names(x)) priv$.input$set(nm,x[[nm]]) }
 ingest_data(d,"test.csv")
 do.call(S,env$APP_DEFAULTS)
 S(selected_samples=rv$od_vars,exclude_timepoints="",metrics_ref_sample=rv$od_vars[1],analysis_metrics=c("auc","max_od"),explorer_x="auc",explorer_y="max_od",analysis_dose_metric="auc",analysis_type="auc",shape_size=1.3,axis_label_font_size=7,journal_family="nature",journal_columns="single",journal_height_mm=65,export_units="mm",export_width=89,export_height=65,axis_text_font_size=6,legend_font_size=6,axis_title_font_size=7,export_dpi=150)
 S(selected_samples=rv$od_vars[1:6],panel_size_mode="fixed",panel_width_mm=46,axis_frame="L",analysis_key_on_axis_figure=TRUE,legend_position="inside-top-left")
 for(pg in list(generate_plot(),generate_analysis_plot("auc"),generate_analysis_plot("normalized"))) {
  stopifnot(!is_placeholder_plot(pg),identical(attr(legend_key_for(pg),"kc_bg"),"transparent"))
  fig <- fixed_figure(pg,"main")
  f <- tempfile(fileext=".svg")
  ggsave(f,fig,width=100,height=90,units="mm")
  svg <- drag_geometry(env$svg_inline_for_preview(f,400,360),fig)
  stopifnot(grepl('data-kc-box="130.3937 130.3937"',svg,fixed=TRUE),grepl("130.39",svg,fixed=TRUE))
 }
 stopifnot(afig_click_data("auc",generate_analysis_plot("auc"))$flipped)
 S(legend_position="inside-custom",legend_x=.4,legend_y=.6)
 stopifnot(identical(attr(main_legend_key(),"kc_bg"),"transparent"))
 S(legend_background="white")
 stopifnot(identical(attr(main_legend_key(),"kc_bg"),"white"))
 S(panel_size_mode="fit",afig_auc__export_w=120,afig_auc__export_h=78)
 stopifnot(grepl("120x78mm",analysis_download_name(),fixed=TRUE))
 stopifnot(identical(require_analysis_figure(active_analysis()),active_analysis()))
 stopifnot(tryCatch({require_analysis_figure(unavailable_figure("Missing input"));FALSE},kc_refused=function(e) TRUE))
 S(kc_afig_legend_drop=list(panel="normalized",inside=TRUE,fx=.5,fy=.4))
 session$flushReact()
 stopifnot(is.null(rv$afig_cfg$auc$legend))
 S(kc_afig_legend_drop=list(panel="auc",inside=TRUE,fx=.5,fy=.4))
 session$flushReact()
 stopifnot(identical(rv$afig_cfg$auc$legend,"inside-custom"))
 cat("PASS size tag, placeholder refusal and stale analysis drop\n")
 cat("PASS preview geometry, flipped axes and legend alpha\n")
})
