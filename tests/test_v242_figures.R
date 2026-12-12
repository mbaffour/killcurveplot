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
 for(ty in unname(env$ANALYSIS_FIGURE_CHOICES)) {
  cat("Rendering",ty,"\n")
  pg <- generate_analysis_plot(ty)
  if(is_placeholder_plot(pg)) stop(ty,": ",placeholder_reason(pg))
  k <- legend_key_for(pg); desc <- figure_legend_text_for(pg)
  cat(ty,"key",!is.null(k),"text",nchar(desc),"\n")
  stopifnot(!is.null(k),nzchar(desc))
  f <- tempfile(fileext=".svg")
  ggsave(f,pg,width=89,height=65,units="mm")
  stopifnot(file.size(f)>1000)
  if(ty=="phenotype_heatmap") stopifnot(grepl("z-score",desc))
  if(ty=="auc") stopifnot(grepl("Trapezoidal",desc),grepl("replicate",desc))
 }
 preview <- function(p,stem) {
   path <- Sys.getenv("KC_TEST_OUTPUT",tempdir())
   ggsave(file.path(path,paste0(stem,".png")),p,width=89,height=65,units="mm",dpi=180,bg="white")
 }
 S(facet_by_group=TRUE,facet_source="pick",facet_n_panels=2,facet_letters="upper",facet_legends="each",panelpick_1_name="First",panelpick_1_samples=rv$od_vars[1:6],panelpick_2_name="Second",panelpick_2_samples=rv$od_vars[7:12],legend_position="right",panel_size_mode="fit")
 stopifnot(isTRUE(attr(main_plot_obj(),"kc_separate_key")))
 preview(main_plot_obj(),"pair")
 stopifnot(!is.null(main_legend_key()))
 x <- canvas_snapshot("main","main_by_group:Second")
 stopifnot(!is.null(x$key),identical(x$fig$theme$legend.position,"none"))
 S(panel_size_mode="fixed",facet_size_mode="share",panel_width_mm=65,panel_height_mm=38,panel_square=TRUE)
 cmp <- panel_composite()
 stopifnot(all(vapply(attr(cmp,"items"),function(g) all(attr(g,"panel_mm")==32.5),logical(1))))
 for(ty in c("heatmap","phenotype_heatmap","qq","main","auc"))
   stopifnot(all(panel_dims_mm(ty)==65))
 cat("Panel test passed\n")
 for(n in c(12,6,2)) {
  S(facet_by_group=FALSE,panel_size_mode="fixed",selected_samples=rv$od_vars[seq_len(n)])
  pg <- generate_analysis_plot("auc")
  stopifnot(!is_placeholder_plot(pg),all(abs(analysis_size_in()*25.4-c(89,65))<.01))
  stopifnot(nrow(pg$data)==n*3)
  stopifnot(isTRUE(all.equal(attr(analysis_plot_obj(),"panel_mm"),c(46,46))))
  preview(analysis_plot_obj(),paste0("auc",n))
  cat(n,"samples",analysis_size_in()*25.4,"mm\n")
 }
 S(selected_samples=rv$od_vars[1:6],afig_auc__tick_pt=7,afig_auc__grid="y",afig_auc__ticks="in",afig_auc__axis_pt=0.7)
 for(frame in unname(env$FRAME_OPTIONS)) {
  S(afig_auc__frame=frame)
  p <- generate_analysis_plot("auc")
  stopifnot(!is_placeholder_plot(p),p$theme$axis.text$size==7,
            inherits(p$theme$panel.border,"element_rect")==(frame=="box"),
            inherits(p$theme$axis.line.x.bottom,"element_line")==(frame %in% c("L","bottom")),
            inherits(p$theme$axis.line.y.left,"element_line")==(frame %in% c("L","left")),
            as.numeric(p$theme$axis.ticks.length)<0,
            identical(afig_cfg_all()$auc$frame,frame))
  preview(analysis_plot_obj(),paste0("frame-",frame))
 }
 stopifnot(is.null(afig_cfg_all()$normalized))
 cat("Frame settings passed\n")
 S(auc_to="30",stats_mark=TRUE)
 txt <- figure_legend_text_for(generate_analysis_plot("auc"))
 stopifnot(grepl("clipped",txt),!grepl("Stars: AUC",txt))
 S(auc_to="",analysis_key_on_figure=FALSE)
 for(ty in c("heatmap","phenotype_heatmap","normalized","auc"))
   stopifnot(!is.null(legend_key_for(generate_analysis_plot(ty))))
 S(main_tabs="Analysis figures",analysis_type="auc")
 session$flushReact()
 stopifnot(identical(output$analysis_key_state,"key"))
 S(analysis_type="dose_response",selected_samples=rv$od_vars[1])
 session$flushReact()
 stopifnot(identical(output$analysis_key_state,"unavailable"))
 cat("Hidden keys, clipping and analysis controls passed\n")
})
