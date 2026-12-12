# Run from the repository root. Only synthetic time series.
suppressPackageStartupMessages({
 library(shiny);library(tidyverse);library(ggpubr);library(scales);library(ggrepel)
 library(ggprism);library(svglite);library(jsonlite);library(patchwork)
})
env <- new.env(); app <- source("Lysis_Curve_App_v28.R",local=env)$value
rp <- data.frame(variable="A",time=1,value=c(1,2,9))
pd <- data.frame(variable="A",time=1,mean_value=4)
stopifnot(all(unlist(env$curve_intervals(pd,"range",1,rp))==c(1,9)),
          all(unlist(env$curve_intervals(pd,"iqr",1,rp))==c(1.5,5.5)),
          grepl("No valid",env$test_count_note(data.frame(p_adj=NA_real_),0)))
d <- data.frame(Time=0:10)
for(i in 1:4) for(j in 1:3) d[[ncol(d)+1]] <- 0.2+i/10+sin((0:10+i)/2)/8+c(-.04,0,.08)[j]
names(d)[-1] <- rep(LETTERS[1:4],each=3)
d[6,3:4] <- NA
testServer(app,{
 S <- session$setInputs
 ingest_data(d,"test.csv")
 do.call(S,env$APP_DEFAULTS)
 S(selected_samples=rv$od_vars,exclude_timepoints="",error_type="sd",error_display_mode="shadow",show_error_caption=TRUE,export_dpi=150)
 p <- generate_plot()
 print(p$labels$caption)
 stopifnot(grepl("Shaded bands",p$labels$caption))
 r <- Filter(function(l) inherits(l$geom,"GeomRibbon"),p$layers)[[1]]$data
 stopifnot(length(unique(r$.run[r$variable=="A"]))==2)
 stopifnot(grepl("Whole figure",output$canvas_main_check))
 x <- canvas_snapshot("main"); stopifnot(!is.null(x$key))
 for(f in env$CANVAS_FORMATS) {
   z <- tempfile(fileext=".zip");canvas_write(x,"bundle",z,f)
   print(unzip(z,list=TRUE)); stopifnot(nrow(unzip(z,list=TRUE))==3)
 }
 S(facet_by_group=TRUE,facet_source="pick",facet_n_panels=2,facet_letters="upper",error_display_mode="bars",panelpick_1_name="First",panelpick_1_samples=c("A","B"),panelpick_2_name="Second",panelpick_2_samples=c("C","D"),canvas_main_target="main_by_group:Second",canvas_main_format="png")
 stopifnot(grepl("Every panel",output$canvas_main_pick$html))
 x <- canvas_snapshot("main","main_by_group:Second"); print(x$text)
 stopifnot(grepl("Second",x$text),!grepl("First",x$text),!is.null(x$key))
 z <- tempfile(fileext=".zip")
 canvas_all("main",z,"svg")
 entries <- unzip(z,list=TRUE)$Name
 print(entries)
 stopifnot(length(entries)==6,length(unique(dirname(entries)))==2)
 S(canvas_main_pin=1)
 stopifnot(length(saved_canvas())==1)
 item <- saved_canvas()[[1]]
 S(canvas_main_saved=basename(item$file),canvas_main_target="whole")
 stopifnot(identical(output$canvas_main_description,item$text),file.exists(item$file))
 S(canvas_main_remove=1);stopifnot(!file.exists(item$file))
 S(facet_by_group=FALSE,compose_panels=c("main","heatmap"),analysis_type="heatmap")
 print(names(compose_info()$panels))
 for(x in list(canvas_snapshot("compose"),canvas_snapshot("compose","main"),canvas_snapshot("analysis"))) {
   z <- tempfile(fileext=".zip");canvas_write(x,"bundle",z,"svg")
   stopifnot(nrow(unzip(z,list=TRUE))>=2)
 }
 S(canvas_question="groups",canvas_design="paired",s22_qq_metric="auc",metrics_ref_sample="A")
 stopifnot(grepl("paired",output$canvas_advice$html),!any(startsWith(setdiff(names(settings_json_list()$global_settings),"canvas_edit"),"canvas_")))
 for (kind in c("qq","auc")) {
   x <- canvas_snapshot(kind); print(x$text); print(output[[paste0("canvas_",kind,"_check")]])
   z <- tempfile(fileext=".zip");canvas_write(x,"bundle",z,"pdf")
   stopifnot(nrow(unzip(z,list=TRUE))>=2)
 }
 z <- tempfile(fileext=".zip");canvas_all("compose",z,"png")
 stopifnot(length(unique(dirname(unzip(z,list=TRUE)$Name)))==2)
 S(error_type="range", y_scale_type="linear",analysis_metrics="auc", metric_error_source="bootstrap")
 for(ty in c("metric_summary","od_at_times","auc","growth_rate","od_rate","metric_explorer","per_time")) {
   if (ty=="metric_explorer") S(explorer_x="auc",explorer_y="max_od")
   pg <- generate_analysis_plot(ty)
   if (is_placeholder_plot(pg)) stop(ty," ",placeholder_reason(pg))
   invisible(ggplot_build(pg))
   if (ty == "growth_rate") stopifnot(any(grepl("No band shown",attr(pg,"figure_note"))))
   if (ty == "metric_summary") stopifnot(!grepl("bootstrap",figure_legend_text_for(pg)))
   if (ty == "auc") {
     a <- Filter(function(l) inherits(l$geom,"GeomErrorbar"),pg$layers)[[1]]$data
     for(j in seq_len(nrow(a))) {
       v <- pg$data$value[pg$data$sample == a$sample[j]]
       stopifnot(isTRUE(all.equal(range(v),c(a$lo[j],a$hi[j]))))
     }
   }
   cat("PASS",ty,"\n")
 }
 cat("PASS canvas exports\n")
})
if (requireNamespace("xml2",quietly=TRUE)) {
  f <- tempfile(fileext=".svg")
  z <- ggplot(data.frame(x=1:3,y=1:3),aes(x,y))+geom_point()+labs(y="Rotated axis")
  env$ggsave(f,z,device=env$export_device("svg"),width=3,height=2)
  env$canvas_svg(f)
  doc <- xml2::read_xml(f)
  nodes <- xml2::xml_find_all(doc,"//*[local-name()='text']")
  stopifnot(length(nodes)>0,all(grepl("pt;",xml2::xml_attr(nodes,"style"))),
            !any(grepl("scale",xml2::xml_attr(nodes,"transform"))),
            all(is.na(xml2::xml_attr(nodes,"textLength"))),
            all(as.numeric(strsplit(xml2::xml_attr(doc,"viewBox")," ")[[1]])==c(0,0,288,192)))
  cat("PASS native SVG dimensions and text\n")
}
