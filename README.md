# ================================================================
# Reproducible research figures: Figure 1-6 and Figure S1-S6
# Manuscript: Resource-function relationships shift along a dryland aridity gradient
# Combined from 12 supplied R scripts; analytical methods are retained.
# All source text and comments use ASCII characters only.
# Source data values and original column names are NOT translated.
# Unicode escapes in quoted strings represent source workbook headers.
#
# INPUTS:
# 1. Original 116-column plant/soil workbook with Sheet1, header in row 2.
# 2. Original 74-site YAS workbook with sheet YAS_Necromass_74sites.
# 3. Xinjiang boundary ESRI shapefile for Figure S1, including sidecars.
#
# IMPORTANT: This program uses ORIGINAL data layouts. A cleaned or merged
# workbook with different columns is not a drop-in replacement. Do not
# change variable selection without rerunning and validating the models.
#
# Edit the path strings below; blank strings trigger one file selection.
# Save figure outputs using the original per-figure export routines.
# ================================================================

MAIN_DATA_FILE <- ""  # Full path to original 116-column workbook.
YAS_DATA_FILE  <- ""  # Full path to separate YAS workbook.
MAP_SHAPEFILE  <- ""  # Full path to Xinjiang .shp file.

# Any section can be disabled to rerun only selected figures.
RUN_FIGURES <- c("Figure1", "Figure2", "Figure3", "Figure4", "Figure5", "Figure6",
                 "FigureS1", "FigureS2", "FigureS3", "FigureS4", "FigureS5", "FigureS6")
CONTINUE_ON_ERROR <- TRUE  # FALSE stops immediately on the first error.

if (any(RUN_FIGURES %in% setdiff(c("Figure1","Figure2","Figure3","Figure4","Figure5","Figure6",
                                  "FigureS1","FigureS2","FigureS3","FigureS4","FigureS5","FigureS6"), "Figure1"))) {
  if (!nzchar(MAIN_DATA_FILE)) {
    message("Choose the ORIGINAL 116-column plant and soil workbook.")
    MAIN_DATA_FILE <- file.choose()
  }
  MAIN_DATA_FILE <- normalizePath(MAIN_DATA_FILE, winslash = "/", mustWork = TRUE)
}
if (any(RUN_FIGURES %in% c("Figure5", "Figure6", "FigureS5", "FigureS6"))) {
  if (!nzchar(YAS_DATA_FILE)) {
    message("Choose the separate 74-site YAS workbook.")
    YAS_DATA_FILE <- file.choose()
  }
  YAS_DATA_FILE <- normalizePath(YAS_DATA_FILE, winslash = "/", mustWork = TRUE)
}
if ("FigureS1" %in% RUN_FIGURES) {
  if (!nzchar(MAP_SHAPEFILE)) {
    message("Choose the Xinjiang boundary .shp file.")
    MAP_SHAPEFILE <- file.choose()
  }
  MAP_SHAPEFILE <- normalizePath(MAP_SHAPEFILE, winslash = "/", mustWork = TRUE)
  if (tolower(tools::file_ext(MAP_SHAPEFILE)) != "shp") stop("MAP_SHAPEFILE must be a .shp file.")
}

.run_results <- list()
run_figure <- function(id, expression) {
  if (!(id %in% RUN_FIGURES)) return(invisible(NULL))
  message("\n========== START ", id, " ==========")
  outcome <- tryCatch({force(expression);list(ok=TRUE, detail="Completed")},
                      error=function(e) list(ok=FALSE, detail=conditionMessage(e)))
  .run_results[[id]] <<- outcome
  message("========== ", if(outcome$ok) "DONE " else "FAILED ", id,
          ": ", outcome$detail, " ==========")
  if (!outcome$ok && !CONTINUE_ON_ERROR) stop(outcome$detail, call.=FALSE)
  invisible(outcome)
}


# ==================== Figure1 ====================
run_figure("Figure1", {
# ================================================================
# Figure 1 | Three mechanistic hypotheses of multifunctionality loss
# Conceptual curves only; no observations or fitted effect sizes.
# Base R + grid (included in R). No data / GIS files / packages needed.
# ================================================================

# 1. Editable figure settings -------------------------------------
W <- 8.6                      # inches (218.44 mm)
H <- 3.4                      # inches (86.36 mm)
DPI <- 1200L
FONT <- "Times New Roman"
TAG_PT <- 15
TITLE_PT <- 11.8
TICK_PT <- 10.8
NOTE_PT <- 10.5
AXIS_TITLE_PT <- 12.5
CURVE_LWD <- 3.4              # grid line width; about 2.55 pt
AXIS_LWD <- 1.15
ZERO_LWD <- 0.85
COL <- c("#008577", "#D98A00", "#2674BD")
INK <- "#161616"

# Output directory: Windows Desktop / OneDrive Desktop, or working dir.
roots <- unique(c(Sys.getenv("OneDrive"), Sys.getenv("OneDriveConsumer"),
                  Sys.getenv("OneDriveCommercial"), Sys.getenv("USERPROFILE"),
                  path.expand("~")))
roots <- roots[nzchar(roots)]
folders <- file.path(roots, "Desktop")
folders <- folders[dir.exists(folders)]
out_dir <- if (nzchar(MAIN_DATA_FILE)) dirname(MAIN_DATA_FILE) else if (length(folders)) folders[1L] else getwd()
if (file.access(out_dir, 2) != 0L) out_dir <- getwd()

# 2. Preserve the previously agreed hypothetical response shapes ---
# x = increasing aridity; y = qualitative multifunctionality loss.
# The arbitrary vertical amplitudes are not comparable effect sizes.
x <- seq(0, 1, length.out = 1001)
y1 <- 0.98 * (1 - exp(-1.45 * x))
y2 <- 0.86 * x^2.15
s <- plogis(13 * (x - 0.67))
y3 <- 0.92 * (s - s[1L])
Y <- list(y1, y2, y3)

# 3. Fixed layout: drawing positions defined in physical inches ----
# This avoids RStudio pane resizing, clipping, and overlapping ticks.
draw_figure <- function(family = FONT) {
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(width = grid::unit(W, "inches"),
                                   height = grid::unit(H, "inches"),
                                   gp = grid::gpar(fontfamily = family)))
  on.exit(grid::popViewport(), add = TRUE)
  grid::grid.rect(gp = grid::gpar(fill = "white", col = NA))

  # Scale the layout if W/H are subsequently edited.
  ux <- function(v) grid::unit(v * W / 8.6, "inches")
  uy <- function(v) grid::unit(v * H / 3.4, "inches")
  txt <- function(label, xx, yy, size, col = INK, bold = FALSE,
                  just = "centre", rot = 0, lineheight = 1.06) {
    grid::grid.text(label, x = ux(xx), y = uy(yy), just = just, rot = rot,
                    gp = grid::gpar(fontfamily = family, fontsize = size,
                                    col = col, lineheight = lineheight,
                                    fontface = if (bold) "bold" else "plain"))
  }
  seg <- function(x0, y0, x1, y1, col = INK, lwd = AXIS_LWD, lty = 1) {
    grid::grid.segments(x0 = ux(x0), y0 = uy(y0), x1 = ux(x1), y1 = uy(y1),
                        gp = grid::gpar(col = col, lwd = lwd, lty = lty,
                                        lineend = "butt"))
  }

  left <- c(0.79, 3.43, 6.07)
  pw <- 2.27
  bottom <- 0.70
  top <- 2.78
  ylim <- c(-0.075, 1.04)
  yy <- function(v) bottom + (v - ylim[1]) / diff(ylim) * (top - bottom)

  titles <- c("Plant carbon-input limitation",
              "Nutrient accessibility limitation",
              "Microbial allocation trade-off")
  notes <- c("Declining plant-derived\nC supply",
             "Increasing constraints\non nutrient acquisition",
             "Shift from growth\nto stress tolerance")
  note_x <- c(0.64, 0.36, 0.33)
  note_y <- c(0.22, 0.68, 0.66)

  for (i in seq_len(3)) {
    L <- left[i]
    R <- L + pw
    xx <- function(v) L + pw * v

    # A common zero baseline and identical axes in all panels.
    seg(L, yy(0), R, yy(0), col = "#AAAAAA", lwd = ZERO_LWD, lty = 2)
    seg(L, bottom, L, top)
    seg(L, bottom, R, bottom)

    # Curves are smooth, with no artificial observations / CIs.
    grid::grid.lines(x = ux(xx(x)), y = uy(yy(Y[[i]])),
                     gp = grid::gpar(col = COL[i], lwd = CURVE_LWD,
                                     lineend = "round", linejoin = "round"))

    for (j in seq_along(c(0, 0.5, 1))) {
      at <- c(0, 0.5, 1)[j]
      seg(xx(at), bottom, xx(at), bottom - 0.065)
      txt(c("Low", "Medium", "High")[j], xx(at), bottom - 0.17, TICK_PT)
    }

    # Qualitative y ticks on the first panel only; no numerical scale.
    if (i == 1L) {
      for (j in 1:2) {
        at <- c(0, 0.95)[j]
        seg(L - 0.065, yy(at), L, yy(at))
        txt(c("0", "+")[j], L - 0.115, yy(at), TICK_PT, just = "right")
      }
    }

    # Separate letter row prevents overlap with long single-line titles.
    txt(letters[i], L - 0.075, 3.22, TAG_PT, bold = TRUE, just = "left")
    txt(titles[i], L + pw / 2, 2.98, TITLE_PT)
    txt(notes[i], xx(note_x[i]), yy(note_y[i]), NOTE_PT, COL[i])
  }

  # Shared labels: both included in every exported device and preview.
  txt("Increasing aridity", (left[1] + left[3] + pw) / 2,
      0.19, AXIS_TITLE_PT)
  txt("Expected multifunctionality loss", 0.20, (bottom + top) / 2,
      AXIS_TITLE_PT, rot = 90)
  invisible(NULL)
}

# 4. Export at the declared dimensions; close devices even on error --
write_plot <- function(open_device, family) {
  open_device()
  on.exit(grDevices::dev.off(), add = TRUE)
  draw_figure(family)
}

stem <- file.path(out_dir, "Figure1_hypotheses_compact")
pdf_file <- paste0(stem, ".pdf")
tif_file <- paste0(stem, "_1200dpi.tiff")
png_file <- paste0(stem, "_preview.png")

has_cairo <- capabilities("cairo")
if (has_cairo) {
  write_plot(function() grDevices::cairo_pdf(pdf_file, width = W, height = H,
                                             family = FONT, bg = "white"), FONT)
  write_plot(function() grDevices::tiff(tif_file, width = W, height = H,
                                       units = "in", res = DPI, type = "cairo",
                                       compression = "lzw", bg = "white"), FONT)
  write_plot(function() grDevices::png(png_file, width = W, height = H,
                                      units = "in", res = 300, type = "cairo",
                                      bg = "white"), FONT)
} else {
  warning("Cairo unavailable. PDF uses Times; raster uses a system serif font.")
  raster_family <- "serif"
  if (.Platform$OS.type == "windows") {
    grDevices::windowsFonts(TNR = grDevices::windowsFont(FONT))
    raster_family <- "TNR"
  }
  write_plot(function() grDevices::pdf(pdf_file, width = W, height = H,
                                       family = "Times", bg = "white"), "Times")
  write_plot(function() grDevices::tiff(tif_file, width = W, height = H,
                                       units = "in", res = DPI,
                                       compression = "lzw", bg = "white"), raster_family)
  write_plot(function() grDevices::png(png_file, width = W, height = H,
                                      units = "in", res = 300, bg = "white"), raster_family)
}

stopifnot(all(file.exists(c(pdf_file, tif_file, png_file))))
cat("\nOutput directory: ", out_dir, "\n", sep = "")
cat("PDF:  ", pdf_file, "\n", sep = "")
cat("TIFF: ", tif_file, "\n", sep = "")
cat("PNG:  ", png_file, "\n", sep = "")
cat(sprintf("TIFF target: %d x %d pixels, %d dpi\n",
            round(W * DPI), round(H * DPI), DPI))

# Open the exact exported PNG rather than relying on RStudio's plot pane.
# Remove/comment the next line if you do not want automatic preview.
if (interactive()) {
  try(utils::browseURL(normalizePath(png_file, winslash = "/")), silent = TRUE)
}

})

# ==================== Figure2 ====================
run_figure("Figure2", {
# Figure 2 | Workbook-specific version for 2026     10.16(2)(1).xlsx
# Source the ENTIRE script, UTF-8. All figures use real plot-level data.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # Optional explicit full path. Otherwise search Desktop first.
SHEET <- "Sheet1"; HEADER_ROW <- 2L
AI_COLUMN <- 114L # final AI column; alternative: 43L (AI (0.00001)), 48L (ERA5L_AI_2010-2025)
NPP_COLUMN <- 45L # NPP, NOT NPP2010-2025 (column 50)
QUADRATIC <- FALSE # Default linear: small number of independent Locations
N_BOOT <- 499L; MIN_CATEGORY <- 5L
SAVE_FULL_STATS <- FALSE # TRUE only if you also want all diagnostic CSVs and bootstrap sensitivity analyses.
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman" # Change to "Arial" if a sans-serif version is preferred.
set.seed(20261205)
message("FIGURE 2: V9 REFINED - Windows R GUI - starting a fresh run.")
ensure_packages <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)]
  if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
  if(any(!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE))) stop("Required R packages not installed.",call.=FALSE)
}
if(!nzchar(DATA_FILE)) {
  home <- path.expand("~")
  roots <- unique(c(home,Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME)
  hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else file.choose()
}
if(!file.exists(DATA_FILE)) stop("Workbook not found: ",DATA_FILE,call.=FALSE)
ensure_packages("readxl")
OUT_DIR <- tempfile(pattern="Figure2_Nature_V9_",tmpdir=dirname(DATA_FILE))
if(!dir.create(OUT_DIR,recursive=TRUE)) stop("Cannot create output folder.")
write_out <- function(x,name) {
  if(SAVE_FULL_STATS || grepl("^ERROR",name))
    utils::write.csv(x,file.path(OUT_DIR,name),row.names=FALSE,na="",fileEncoding="UTF-8")
}
# Exactly 116 columns; row 2 is the real header, row 3 onwards are observations.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet=SHEET,range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
if(nrow(raw)<2L || ncol(raw)!=116L) stop("Workbook does not match the inspected Sheet1 structure.")
headers <- trimws(as.character(unlist(raw[1,,drop=FALSE],use.names=FALSE)))
expected <- c(Plot="Number Plot",Location="Location",Longitude="lon",Latitude="lat",NPP=if(NPP_COLUMN==45L) "NPP" else if(NPP_COLUMN==50L) "NPP2010-2025" else stop("Unsupported NPP_COLUMN"),POC="\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg",MAOC="\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg",MBC="MBC\u542B\u91CF(mg/kg)",MBP="\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg",AI=if(AI_COLUMN==114L) "AI" else if(AI_COLUMN==43L) "AI (0.00001)" else if(AI_COLUMN==48L) "ERA5L_AI_2010-2025" else stop("Unsupported AI_COLUMN"))
idx <- c(Plot=7L,Location=1L,Longitude=15L,Latitude=16L,NPP=NPP_COLUMN,POC=71L,MAOC=72L,MBC=79L,MBP=82L,AI=AI_COLUMN)
if(!identical(unname(headers[idx]),unname(expected))) {
  print(data.frame(Variable=names(idx),Expected=unname(expected),Found=headers[idx]));stop("Header mismatch: choose the original workbook.",call.=FALSE)
}
source_dry <- headers[AI_COLUMN]; sign_dry <- -1
write_out(data.frame(Variable=names(idx),Excel_column=unname(idx),Source=unname(expected)),"01_column_mapping.csv")
raw <- raw[-1,,drop=FALSE]; excel_row <- seq_len(nrow(raw))+2L
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad)){write_out(data.frame(Excel_row=excel_row[bad],Variable=k,Original=s[bad]),"ERROR_invalid_numeric.csv");stop("Invalid number in ",k,"; see ERROR_invalid_numeric.csv",call.=FALSE)};v[!is.finite(v)]<-NA_real_;v}
rows <- data.frame(Excel_row=excel_row,Plot=clean(raw[[idx['Plot']]]),Location=clean(raw[[idx['Location']]]),stringsAsFactors=FALSE)
for(k in setdiff(names(idx),c("Plot","Location"))) rows[[k]]<-num(raw[[idx[k]]],k)
# Entirely blank trailing rows may be skipped, but not non-empty rows without IDs.
measure <- setdiff(names(idx),c("Plot","Location"))
empty <- is.na(rows$Plot)&is.na(rows$Location)&rowSums(!is.na(rows[,measure,drop=FALSE]))==0L
rows <- rows[!empty,,drop=FALSE]
if(anyNA(rows$Plot)||anyNA(rows$Location)) stop("A nonempty row lacks Plot or Location.")
funcs <- c("NPP","POC","MAOC","MBC","MBP")
if(any(as.matrix(rows[,c(funcs,"AI")])<0,na.rm=TRUE)) stop("Unexpected negative measurement.")
# Repeated species rows contain repeated plot-level measurements. Collapse exact
# duplicates, never use plant rows as independent samples or weight by species count.
# Where values disagree, exclude the entire plot pending source correction.
key <- interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE)
groups <- split(seq_len(nrow(rows)),key)
qc <- list(); conflict_rows <- list(); plots_list <- vector("list",length(groups))
for(i in seq_along(groups)){
  g <- rows[groups[[i]],,drop=FALSE]
  vals <- lapply(measure,function(k) unique(g[[k]][!is.na(g[[k]])]));names(vals)<-measure
  bad <- names(vals)[vapply(vals,length,integer(1))>1L]
  out <- data.frame(Plot=g$Plot[1],Location=g$Location[1],Species_rows=nrow(g),stringsAsFactors=FALSE)
  for(k in measure) out[[k]] <- if(length(vals[[k]])==1L) vals[[k]][1] else NA_real_
  out$Conflict <- paste(bad,collapse="; ")
  out$Missing <- paste(names(vals)[vapply(vals,length,integer(1))==0L],collapse="; ")
  out$Status <- if(length(bad)) "Conflicting values: excluded" else if(nzchar(out$Missing)) "Incomplete: excluded" else "Included"
  if(length(bad)) conflict_rows[[length(conflict_rows)+1L]]<-g
  plots_list[[i]]<-out
}
all_plots <- do.call(rbind,plots_list)
write_out(all_plots,"02_all_74_plots_QC.csv")
if(length(conflict_rows)) write_out(do.call(rbind,conflict_rows),"03_conflicting_source_rows.csv")
write_out(all_plots[all_plots$Status!="Included",,drop=FALSE],"03_excluded_plots.csv")
d <- all_plots[all_plots$Status=="Included",c("Plot","Location",measure),drop=FALSE]
cat("Species records: ",nrow(rows),"; unique plots: ",nrow(all_plots),"; complete before conflicts: ",sum(!nzchar(all_plots$Missing)),"; included: ",nrow(d),"\n",sep="")
if(nrow(d)<15L) stop("Too few complete non-conflicting plots; check QC.")
d$Dryness_raw <- -d$AI
if(any(abs(d$Longitude)>180)||any(abs(d$Latitude)>90))stop("Invalid coordinates.")
d$Location <- factor(d$Location)
d$PlotID <- interaction(d$Location,d$Plot,drop=TRUE)
stopifnot(!anyDuplicated(d$PlotID),all(complete.cases(d)))
if(nlevels(d$Location)<2L)stop("Too few independent Locations.")
ensure_packages(c("lme4","nnet","ragg","systemfonts"))
suppressPackageStartupMessages(library(lme4))
z <- function(v) { if(!is.finite(sd(v)) || sd(v)==0) stop("A required numeric variable has zero variance."); as.numeric(scale(v)) }
d$Dryness <- z(d$Dryness_raw); d$Lon <- z(d$Longitude); d$Lat <- z(d$Latitude)
if(qr(cbind(1,d$Dryness,d$Lon,d$Lat))$rank<4) stop("Dryness and spatial covariates are exactly collinear.")
if(nlevels(d$Location)<15) warning("Fewer than 15 Locations: cluster-level uncertainty may be substantial.")
if(nrow(d)<30) warning("Small common sample: use particular caution interpreting fitted patterns.")
cat("Complete plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# Z scores are calculated ONCE, on exactly the same common sample.
for(k in funcs) d[[paste0("Z_",k)]] <- z(d[[k]])
d$Plant <- d$Z_NPP
d$Soil <- (d$Z_POC+d$Z_MAOC)/2
d$Microbe <- (d$Z_MBC+d$Z_MBP)/2
dims <- c("Plant","Soil","Microbe")
D <- as.matrix(d[,dims]); d$EMF <- rowMeans(D)
d$EMF_5equal <- rowMeans(d[,paste0("Z_",funcs)])
d$FBG <- d$EMF-apply(D,1,min)
d$FSD <- apply(D,1,sd)
# Rank sensitivity: put all dimensions on the same empirical percentile scale.
# This checks whether unequal dimension variances influence bottleneck identity.
percentile <- function(v) (rank(v,ties.method="average")-.5)/length(v)
P <- apply(D,2,percentile)
colnames(P) <- dims
d$FBG_rank <- rowMeans(P)-apply(P,1,min)
weak_weights <- function(M) {
  w <- 1*(abs(M-apply(M,1,min)) < 1e-10)
  w/rowSums(w)
}
W <- weak_weights(D); W_rank <- weak_weights(P)
colnames(W) <- colnames(W_rank) <- dims
for(k in dims) {d[[paste0("Weak_",k)]] <- W[,k]; d[[paste0("RankWeak_",k)]] <- W_rank[,k]}
write_out(d,"04_plot_function_scores.csv")
write_out(data.frame(Dimension=dims, SD=apply(D,2,sd), Weakest_count=colSums(W), Rank_weakest_count=colSums(W_rank)),"05_dimension_diagnostics.csv")

# 2. MODELS -------------------------------------------------------
# Plot-level models: random Location intercept where repeated plots exist.
# For panel b use plot intercept for repeated functions in the same plot.
# All model comparisons use ML (not REML). Fixed-effect CI = Wald 95%.
use_location <- any(table(d$Location)>1)
if(!use_location) message("One plot per Location: panel a/c use LM; panel b uses plot random intercept.")
term <- if(QUADRATIC) "(Dryness + I(Dryness^2))" else "Dryness"
fit_model <- function(response, data=d, long=FALSE, interaction=TRUE) {
  fixed <- if(long) paste0(term,if(interaction) " * Function" else " + Function"," + Lon + Lat") else paste(term,"+ Lon + Lat")
  rnd <- c(if(use_location) "(1 | Location)", if(long) "(1 | PlotID)")
  f <- as.formula(paste(response,"~",paste(c(fixed,rnd),collapse=" + ")))
  if(length(rnd)) lme4::lmer(f,data=data,REML=FALSE) else lm(f,data=data)
}
fixed_formula <- function(m) if(inherits(m,"merMod")) lme4::nobars(formula(m)) else formula(m)
coef_fixed <- function(m) if(inherits(m,"merMod")) lme4::fixef(m) else coef(m)
mm <- function(m,new) {
  X <- model.matrix(delete.response(terms(fixed_formula(m))),new)
  b <- coef_fixed(m)
  if(anyNA(b) || !all(names(b)%in%colnames(X))) stop("Rank-deficient model; inspect data.")
  X[,names(b),drop=FALSE]
}
pred <- function(m,new) {
  X <- mm(m,new); b <- coef_fixed(m); V <- as.matrix(vcov(m))
  fit <- as.numeric(X%*%b); se <- sqrt(pmax(0,rowSums((X%*%V)*X)))
  cbind(new,fit=fit,lower=fit-1.96*se,upper=fit+1.96*se)
}
model_table <- function(m,label) {
  b <- coef_fixed(m); se <- sqrt(diag(as.matrix(vcov(m))))
  data.frame(Model=label,Term=names(b),Estimate=unname(b),SE=unname(se),Lower=unname(b-1.96*se),Upper=unname(b+1.96*se),P_Wald=unname(2*pnorm(-abs(b/se))),Singular=if(inherits(m,"merMod")) lme4::isSingular(m) else FALSE)
}
# Model diagnostics are written to a text file; singular fits are flagged.
long <- do.call(rbind,lapply(dims,function(k) data.frame(PlotID=d$PlotID,Location=d$Location,Dryness=d$Dryness,Lon=d$Lon,Lat=d$Lat,Function=k,Score=d[[k]])))
long$Function <- factor(long$Function,levels=dims)
ma <- fit_model("EMF"); mb <- fit_model("Score",long=TRUE,data=long)
mb0 <- tryCatch(fit_model("Score",long=TRUE,data=long,interaction=FALSE),error=function(e){warning(conditionMessage(e));NULL})
mc <- fit_model("FBG")
# Use actual observation identities and ML likelihoods, not the symbolic
# data= expressions in the stored calls. lme4::anova can reject identical
# observations if one model was fitted with data=data and another data=d.
compare_nested <- function(m0,m1) {
  f0 <- model.frame(m0); f1 <- model.frame(m1)
  if(nobs(m0)!=nobs(m1) || !identical(rownames(f0),rownames(f1)) ||
     !isTRUE(all.equal(model.response(f0),model.response(f1),check.attributes=FALSE)))
    stop("Nested comparison: observations or responses differ.",call.=FALSE)
  if(inherits(m0,"merMod") != inherits(m1,"merMod"))
    stop("Nested comparison: model families differ.",call.=FALSE)
  if(inherits(m0,"merMod") && (lme4::isREML(m0)||lme4::isREML(m1)))
    stop("Nested comparison requires maximum likelihood (ML).",call.=FALSE)
  l0 <- logLik(m0); l1 <- logLik(m1)
  df <- as.numeric(attr(l1,"df")-attr(l0,"df"))
  lr <- 2*as.numeric(l1-l0)
  if(df<=0 || !is.finite(lr) || lr < -1e-4)
    stop("Nested comparison: invalid likelihood difference; check convergence.",call.=FALSE)
  lr <- max(0,lr)
  data.frame(LR=lr,df=df,P=pchisq(lr,df,lower.tail=FALSE))
}
# An inference annotation is optional, not a condition for graphics export.
safe_compare <- function(m0,m1) {
  if(is.null(m0)||is.null(m1)) return(data.frame(LR=NA_real_,df=NA_real_,P=NA_real_))
  tryCatch(compare_nested(m0,m1),error=function(e){
    warning("Model comparison unavailable: ",conditionMessage(e),call.=FALSE)
    data.frame(LR=NA_real_,df=NA_real_,P=NA_real_)
  })
}
interaction_test <- safe_compare(mb0,mb)
write_out(interaction_test,"07_function_interaction_LRT.csv")
main_models <- list(EMF=ma,Function=mb,FBG=mc)
write_out(do.call(rbind,lapply(names(main_models),function(k) model_table(main_models[[k]],k))),"06_main_model_coefficients.csv")
# Display fixed-effect predictions at mean standardized longitude/latitude.
# Main panels are limited to the observed dryness range; no extrapolation.
xseq <- seq(min(d$Dryness),max(d$Dryness),length.out=150)
new <- data.frame(Dryness=xseq,Lon=0,Lat=0)
pa <- pred(ma,new); pc <- pred(mc,new)
# Panel b: change relative to the 10th percentile of observed Dryness.
# Center each function to its own fitted reference value. CI includes covariance.
ref <- unname(quantile(d$Dryness,.10)); hi <- unname(quantile(d$Dryness,.90))
newb <- expand.grid(Dryness=seq(ref,max(d$Dryness),length.out=150),Function=factor(dims,levels=dims));newb$Lon<-0;newb$Lat<-0
newref <- newb;newref$Dryness <- ref
X <- mm(mb,newb)-mm(mb,newref); V <- as.matrix(vcov(mb)); b <- coef_fixed(mb)
newb$fit <- as.numeric(X%*%b); se <- sqrt(pmax(0,rowSums((X%*%V)*X)))
newb$lower <- newb$fit-1.96*se; newb$upper <- newb$fit+1.96*se
# Direct differences in model-predicted changes between the 10th and 90th percentiles.
lo_df <- data.frame(Dryness=ref,Function=factor(dims,levels=dims),Lon=0,Lat=0)
hi_df <- lo_df;hi_df$Dryness <- hi
DX <- mm(mb,hi_df)-mm(mb,lo_df)
contrast <- function(L,label){est<-as.numeric(L%*%b);se<-sqrt(max(0,as.numeric(L%*%V%*%L)));data.frame(Contrast=label,Estimate=est,SE=se,Lower=est-1.96*se,Upper=est+1.96*se,P=if(se>0) 2*pnorm(-abs(est/se)) else NA_real_)}
pairs <- combn(seq_along(dims),2)
ct <- do.call(rbind,lapply(seq_len(ncol(pairs)),function(i){j<-pairs[,i];contrast(DX[j[1],]-DX[j[2],],paste(dims[j[1]],"-",dims[j[2]]))}))
ct$P_Holm <- p.adjust(ct$P,"holm")
write_out(ct,"09_function_change_pairwise_contrasts.csv")
write_out(pa,"10_panel_a_predictions.csv");write_out(newb,"11_panel_b_predictions.csv");write_out(pc,"12_panel_c_predictions.csv")

# 3. WEAKEST-FUNCTION PROBABILITY ---------------------------------
# Relative weakest domain is an operational descriptor, not causal limitation.
# Ties receive fractional weights, not arbitrary class assignment.
# Location-cluster bootstrap keeps all plots within sampled Locations together.
fit_weak <- function(dd, WW, target){
  zlong <- do.call(rbind,lapply(seq_along(dims),function(j) data.frame(Weak=factor(dims[j],levels=dims),Dryness=dd$Dryness,Lon=dd$Lon,Lat=dd$Lat,wt=WW[,j])))
  zlong <- zlong[zlong$wt>0,]
  if(any(colSums(WW)<1)) return(NULL)
  m <- tryCatch(nnet::multinom(Weak~Dryness+Lon+Lat,data=zlong,weights=wt,trace=FALSE,maxit=500),error=function(e)NULL)
  if(is.null(m) || m$convergence!=0) return(NULL)
  p <- tryCatch(predict(m,newdata=target,type="probs"),error=function(e)NULL)
  if(is.null(p)||!is.matrix(p)||!all(dims%in%colnames(p))||any(!is.finite(p))) return(NULL)
  p[,dims,drop=FALSE]
}
# Fixed tertile boundaries used ONLY for descriptive fallback.
q <- unique(as.numeric(quantile(d$Dryness,c(1/3,2/3))))
bins_ok <- length(q)==2
bin_id <- function(x) cut(x,c(-Inf,q,Inf),labels=FALSE,include.lowest=TRUE)
empirical <- function(dd,WW){
  if(!bins_ok) return(NULL)
  zz <- bin_id(dd$Dryness)
  out <- t(vapply(1:3,function(j) if(any(zz==j)) colMeans(WW[zz==j,,drop=FALSE]) else rep(NA_real_,3),numeric(3)))
  colnames(out)<-dims;out
}
weak_analysis <- function(WW, label, bootstrap=FALSE){
  main <- if(all(colSums(WW)>=MIN_CATEGORY)) fit_weak(d,WW,new) else NULL
  mode <- if(is.null(main)) "Descriptive tertile proportions" else "Multinomial model"
  if(is.null(main)) main <- empirical(d,WW)
  if(is.null(main)) stop("Cannot fit weakest-function model and dryness tertiles are not distinct.")
  if(!bootstrap){
    xx <- if(mode=="Multinomial model") xseq else 1:3
    tab <- do.call(rbind,lapply(seq_along(dims),function(j) data.frame(x=xx,Function=factor(dims[j],levels=dims),prob=main[,j],Method=mode)))
    return(list(tab=tab,mode=mode))
  }
  locrows <- split(seq_len(nrow(d)),d$Location)
  B <- array(NA_real_,dim=c(nrow(main),3,N_BOOT))
  for(i in seq_len(N_BOOT)){
    ii <- unlist(sample(locrows,length(locrows),replace=TRUE),use.names=FALSE)
    v <- if(mode=="Multinomial model") fit_weak(d[ii,,drop=FALSE],WW[ii,,drop=FALSE],new) else empirical(d[ii,,drop=FALSE],WW[ii,,drop=FALSE])
    if(!is.null(v)) B[,,i] <- v
  }
  # Suppress unreliable intervals if fewer than 80% of bootstrap draws succeed.
  ok <- apply(B,c(1,2),function(v)sum(is.finite(v)))
  ci <- function(v,p) if(sum(is.finite(v))>=ceiling(.8*N_BOOT)) unname(quantile(v,p,na.rm=TRUE)) else NA_real_
  low <- apply(B,c(1,2),ci,p=.025); up <- apply(B,c(1,2),ci,p=.975)
  xx <- if(mode=="Multinomial model") xseq else 1:3
  tab <- do.call(rbind,lapply(seq_along(dims),function(j) data.frame(x=xx,Function=factor(dims[j],levels=dims),prob=main[,j],lower=low[,j],upper=up[,j],Bootstrap_valid=ok[,j],Method=mode)))
  if(mode!="Multinomial model") tab$n <- rep(as.integer(table(factor(bin_id(d$Dryness),levels=1:3))),3)
  write_out(tab,paste0("13_bottleneck_",label,".csv"))
  # Paired high-minus-low probability changes, with cluster-bootstrap intervals.
  # Model: use observed 10th and 90th percentile (nearest plotted grid points).
  # Fallback: use the high and low descriptive tertiles.
  ij <- if(mode=="Multinomial model") c(which.min(abs(xseq-ref)),which.min(abs(xseq-hi))) else c(1L,3L)
  changes <- B[ij[2],,]-B[ij[1],,]
  if(is.null(dim(changes))) changes <- matrix(changes,nrow=3)
  delta <- data.frame(Function=dims,Low=main[ij[1],],High=main[ij[2],],Change=main[ij[2],]-main[ij[1],],
    Lower=apply(changes,1,ci,p=.025),Upper=apply(changes,1,ci,p=.975),
    Bootstrap_valid=rowSums(is.finite(changes)),Method=mode)
  write_out(delta,paste0("14_bottleneck_change_",label,".csv"))
  list(tab=tab,mode=mode)
}
wd <- weak_analysis(W,"zscore",bootstrap=FALSE)
if(wd$mode=="Multinomial model" && any(wd$tab$prob > .995)) message("Note: fitted probabilities near one; check separation and uncertainty before manuscript interpretation.")

# 4. DIRECT VECTOR DRAWING: fixed positions; no ggplot or patchwork scaling.
# All physical sizes below are independent of the screen and TIFF resolution.
font_db <- systemfonts::system_fonts()
if(!any(tolower(font_db$family)==tolower(FONT))) {
  alternatives <- if(FONT=="Times New Roman") c("Liberation Serif","Arial") else c("Liberation Sans","Arial")
  ok <- alternatives[tolower(alternatives)%in%tolower(font_db$family)]
  if(!length(ok)) stop("Requested font is unavailable. Set FONT to an installed font.",call.=FALSE)
  warning("Font not found: ",FONT,". Using ",ok[1]); FONT <- ok[1]
}
COL <- c(Plant="#168588",Soil="#BE873B",Microbe="#3974A5")
LAB <- c(Plant="Plant production",Soil="Soil C pools",Microbe="Microbial biomass")
INK <- "#354B5A"; GAP <- "#80619D"; AX <- "#171717"
# Font sizes in physical points; lines in grid's lwd units (~0.75 pt/unit).
FS <- list(tag=12.5,axis=9.5,tick=8.7,stat=8.4,legend=8.7,header=10.0)
LW <- list(axis=1.25,tick=1.10,fit=2.25,zero=.85,edge=.60)
fmt_p <- function(p) if(!is.finite(p)) "P not available" else if(p<.001) "P < 0.001" else paste0("P = ",formatC(p,format="f",digits=3))
dry_p <- function(m,response){
  f0 <- as.formula(paste(response,"~ Lon + Lat",if(use_location) "+ (1 | Location)" else ""))
  m0 <- tryCatch(if(use_location) lme4::lmer(f0,data=d,REML=FALSE) else lm(f0,data=d),error=function(e)NULL)
  safe_compare(m0,m)$P[1]
}
p_a <- dry_p(ma,"EMF"); p_c <- dry_p(mc,"FBG"); p_int <- interaction_test$P[1]
spatial_y <- function(response,m) {
  cf <- coef_fixed(m); d[[response]]-cf[["Lon"]]*d$Lon-cf[["Lat"]]*d$Lat
}
ya <- spatial_y("EMF",ma); yc <- spatial_y("FBG",mc)
xr <- range(d$Dryness); xr <- xr+c(-1,1)*diff(xr)*.045
xb <- pretty(range(d$Dryness),n=4); xb <- xb[xb>=xr[1]&xb<=xr[2]]
# Tick ranges include all real observations and model intervals.
y_limits <- function(v,n=4,include_zero=FALSE){
  vv <- v[is.finite(v)]; if(include_zero) vv <- c(vv,0)
  if(!length(vv)) stop("No finite data for axis.")
  t <- pretty(range(vv),n=n); r <- range(t); if(diff(r)==0) r<-r+c(-1,1)
  list(lim=r+c(-1,1)*diff(r)*.035,breaks=t)
}
A <- y_limits(c(ya,pa$lower,pa$upper),n=5)
B <- y_limits(c(newb$lower,newb$upper),n=4,include_zero=TRUE)
C <- y_limits(c(yc,pc$lower,pc$upper),n=4,include_zero=TRUE)
# Device-relative plot boundaries, in inches: two identical aligned columns.
# Leave genuine space for axes and annotations rather than shrinking panels.
XLEFT <- c(.72,3.78); PW <- 2.24
YBOTTOM <- c(2.98,.81); PH <- 1.64
HEADERS <- c("Overall functioning", "Functional responses", "Functional imbalance", "Weakest function")
STRIP <- c("#E9EDF0", "#EDF1F1", "#EFEBF3", "#EDF1F1")
# Text drawn at physical page positions, outside clip viewports.
U <- function(x) grid::unit(x,"inches")
text_at <- function(label,x,y,size=FS$tick,col=AX,face="plain",just="centre",rot=0){
  grid::grid.text(label,x=U(x),y=U(y),just=just,rot=rot,
    gp=grid::gpar(fontfamily=FONT,fontsize=size,col=col,fontface=face))
}
seg_at <- function(x0,y0,x1,y1,col=AX,lwd=LW$axis,lty=1){
  grid::grid.segments(U(x0),U(y0),U(x1),U(y1),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="butt"))
}
# Use simple formatter without pipe or version-specific syntax.
fmt_tick <- function(x) vapply(x,function(v){if(abs(v)<1e-10) "0" else format(v,trim=TRUE,scientific=FALSE,digits=6)},character(1))
open_panel <- function(i,ylim,yb,ylabel,stat="",xlim=xr,xticks=xb,xlabels=fmt_tick(xticks),ylabels=fmt_tick(yb)){
  j <- (i-1)%%2+1; k <- (i-1)%/%2+1; x0 <- XLEFT[j]; y0 <- YBOTTOM[k]
  # A separate strip and statistics row keep all annotations off the data.
  hy <- y0+PH+.30
  grid::grid.rect(x=U(x0),y=U(hy),width=U(PW),height=U(.185),
    just=c("left","centre"),gp=grid::gpar(fill=STRIP[i],col=NA))
  text_at(HEADERS[i],x0+PW/2,hy,FS$header,face="bold")
  text_at(letters[i],x0-.19,hy,FS$tag,face="bold")
  if(nzchar(stat)) text_at(stat,x0+.025,y0+PH+.105,FS$stat,just=c("left","centre"))
  text_at(ylabel,x0-.51,y0+PH/2,FS$axis,face="plain",rot=90)
  for(h in seq_along(yb)){
    yy <- y0+PH*(yb[h]-ylim[1])/diff(ylim)
    seg_at(x0-.037,yy,x0,yy,lwd=LW$tick)
    text_at(ylabels[h],x0-.072,yy,FS$tick,just=c("right","centre"))
  }
  for(h in seq_along(xticks)){
    xx <- x0+PW*(xticks[h]-xlim[1])/diff(xlim)
    seg_at(xx,y0-.037,xx,y0,lwd=LW$tick)
    if(k==2L || wd$mode!="Multinomial model") text_at(xlabels[h],xx,y0-.12,FS$tick)
  }
  grid::pushViewport(grid::viewport(x=U(x0),y=U(y0),width=U(PW),height=U(PH),just=c("left","bottom"),xscale=xlim,yscale=ylim,clip="on"))
  invisible(list(x=x0,y=y0))
}
close_panel <- function(pos){
  grid::popViewport()
  seg_at(pos$x,pos$y,pos$x+PW,pos$y)
  seg_at(pos$x,pos$y,pos$x,pos$y+PH)
}
N <- function(v) grid::unit(v,"native")
line_native <- function(x,y,col,lwd=LW$fit,lty=1){
  grid::grid.lines(N(x),N(y),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="round",linejoin="round"))
}
ribbon <- function(x,lo,hi,col,alpha=.13){
  grid::grid.polygon(N(c(x,rev(x))),N(c(lo,rev(hi))),gp=grid::gpar(fill=grDevices::adjustcolor(col,alpha.f=alpha),col=NA))
}
points_native <- function(x,y,col){
  grid::grid.points(N(x),N(y),pch=21,size=grid::unit(1.35,"mm"),
    gp=grid::gpar(fill=grDevices::adjustcolor(col,alpha.f=.76),col="white",lwd=.35))
}
trend_panel <- function(i,y,prediction,rangeinfo,col,ylab,p){
  pos <- open_panel(i,rangeinfo$lim,rangeinfo$breaks,ylab,fmt_p(p))
  ribbon(prediction$Dryness,prediction$lower,prediction$upper,col,.14)
  points_native(d$Dryness,y,col)
  line_native(prediction$Dryness,prediction$fit,col,lty=if(is.finite(p)&&p<.05) 1 else 2)
  close_panel(pos)
}
render_figure <- function(){
  # Fresh output device: exactly ONE grid.newpage call; no hidden print/grob page.
  grid::grid.newpage()
  # a. Overall functioning
  trend_panel(1,ya,pa,A,INK,"Multifunctionality (EMF)",p_a)
  # b. Functional response: all three model intervals retained, lightly shaded.
  pos <- open_panel(2,B$lim,B$breaks,"Change in function score",paste0("Dryness \u00d7 function: ",fmt_p(p_int)))
  line_native(xr,c(0,0),"#A1A1A1",lwd=LW$zero,lty=2)
  for(k in dims){tt<-newb[newb$Function==k,];ribbon(tt$Dryness,tt$lower,tt$upper,COL[[k]],.085)}
  for(k in dims){tt<-newb[newb$Function==k,];line_native(tt$Dryness,tt$fit,COL[[k]])}
  close_panel(pos)
  # c. Functional imbalance: nonsignificant fit shown dashed.
  trend_panel(3,yc,pc,C,GAP,"Functional gap",p_c)
  # d. Probability / fallback proportions: no artificial smoothing or values.
  if(wd$mode=="Multinomial model"){
    pos <- open_panel(4,c(0,1),seq(0,1,.25),"Weakest function (%)","Model-predicted probabilities",ylabels=c("0","25","50","75","100"))
    tab <- wd$tab
    prob <- sapply(dims,function(k)tab$prob[tab$Function==k]); xx <- tab$x[tab$Function==dims[1]]
    base <- rep(0,nrow(prob))
    for(j in seq_along(dims)){
      top <- base+prob[,j]
      ribbon(xx,base,top,COL[[dims[j]]],.76)
      if(j<length(dims)) line_native(xx,top,"white",lwd=LW$edge)
      base <- top
    }
    close_panel(pos)
  } else {
    pos <- open_panel(4,c(0,1),seq(0,1,.25),"Probability (%)","Observed proportions",xlim=c(.45,3.55),xticks=1:3,xlabels=c("Low","Medium","High"),ylabels=c("0","25","50","75","100"))
    tab <- wd$tab; prob <- sapply(dims,function(k)tab$prob[tab$Function==k]);base<-rep(0,nrow(prob))
    for(j in seq_along(dims)){
      top<-base+prob[,j]
      for(i in seq_len(nrow(prob))) if(is.finite(top[i])) grid::grid.rect(x=N(i),y=N((top[i]+base[i])/2),width=N(.65),height=N(top[i]-base[i]),gp=grid::gpar(fill=COL[[dims[j]]],col="white",lwd=.40))
      base<-top
    }
    close_panel(pos)
  }
  # Shared axis title and compact centered legend; same physical sizes on all devices.
  if(wd$mode=="Multinomial model") text_at("Dryness (standardized)",mean(XLEFT)+PW/2,.37,FS$axis,face="bold")
  else {text_at("Dryness (standardized)",XLEFT[1]+PW/2,.37,FS$axis,face="bold");text_at("Dryness tertile",XLEFT[2]+PW/2,.37,FS$axis,face="bold")}
  # Calculate text widths on the actual device to ensure centered, non-overlapping legend.
  label_widths <- vapply(unname(LAB[dims]),function(lab) {
    grid::convertWidth(grid::grobWidth(grid::textGrob(lab,gp=grid::gpar(fontfamily=FONT,fontsize=FS$legend))),"inches",valueOnly=TRUE)
  },numeric(1))
  keyw <- .18; keygap <- .065; itemgap <- .23
  total <- sum(label_widths)+length(dims)*(keyw+keygap)+(length(dims)-1)*itemgap
  lx <- (WIDTH-total)/2
  for(j in seq_along(dims)){
    k <- dims[j]
    grid::grid.rect(x=U(lx),y=U(.13),width=U(keyw),height=U(.085),just=c("left","centre"),gp=grid::gpar(fill=grDevices::adjustcolor(COL[[k]],alpha.f=.25),col=NA))
    seg_at(lx+.015,.13,lx+keyw-.015,.13,COL[[k]],lwd=LW$fit)
    text_at(LAB[[k]],lx+keyw+keygap,.13,FS$legend,just=c("left","centre"))
    lx <- lx+keyw+keygap+label_widths[j]+itemgap
  }
  invisible(NULL)
}
# 5. Export: no screen capture; one page per device, directly from vector commands.
export <- function(opener){opener(); id <- grDevices::dev.cur(); on.exit(grDevices::dev.off(id),add=TRUE);render_figure()}
stem <- file.path(OUT_DIR,"Figure2_Nature_V9")
export(function()ragg::agg_png(paste0(stem,"_preview.png"),width=WIDTH,height=HEIGHT,units="in",res=300,background="white"))
export(function()ragg::agg_tiff(paste0(stem,"_1200dpi.tiff"),width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white"))
if(capabilities("cairo")){
  tryCatch(export(function()grDevices::cairo_pdf(paste0(stem,".pdf"),width=WIDTH,height=HEIGHT,family=FONT,bg="white")),error=function(e)warning("PDF unavailable: ",conditionMessage(e)))
}else warning("Cairo PDF is unavailable; the TIFF and PNG have been saved.")
# Small report, not a flood of tables; note that extreme probabilities need checking.
writeLines(c(paste("Input:",DATA_FILE),paste("n:",nrow(d),"Locations:",nlevels(d$Location)),paste("Font:",FONT),paste("a:",fmt_p(p_a)),paste("b interaction:",fmt_p(p_int)),paste("c:",fmt_p(p_c)),paste("d:",wd$mode),"a/c points adjusted for longitude and latitude; fixed-effect 95% Wald confidence intervals.","b change relative to observed Dryness 10th percentile; 95% Wald confidence intervals.","d relative weakest-function probabilities, not causal limitation. Check near-separation and uncertainty before interpreting probabilities near 0 or 1.","Singular mixed-model fits should be evaluated before manuscript inference."),file.path(OUT_DIR,"Figure2_notes.txt"))
cat("\nFigure 2 saved: ",normalizePath(OUT_DIR),"\n",sep="")
if(interactive() && .Platform$OS.type=="windows") tryCatch(shell.exec(normalizePath(paste0(stem,"_preview.png"))),error=function(e)NULL)
},envir=new.env(parent=globalenv()))

})

# ==================== Figure3 ====================
run_figure("Figure3", {
# Figure 3 | Plant carbon-input limitation hypothesis (H1)
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
N_BOOT <- 399L # Location-level bootstrap for changes in Dryness coefficients
set.seed(20261205)
message("Figure 3 | Carbon-input limitation | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else file.choose()
}
if(!file.exists(DATA_FILE)) stop("Workbook not found.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure3_H1_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,POC=71L,MAOC=72L,DOC=73L,MBC=79L,MBP=82L,Va=84L,Sa=85L,Vl=86L,Pc=87L,Sl=88L,Vk=89L,Fe=90L,Sk=91L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u6837\u54C1\u4E2DDOC\u542B\u91CF(mg/kg)","MBC\u542B\u91CF(mg/kg)","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","\u9999\u8349\u9178","\u4E01\u9999\u9178","\u9999\u8349\u919B","\u5BF9\u9999\u8C46\u9178","\u4E01\u9999\u919B","\u9999\u8349\u916E","\u963F\u9B4F\u9178","\u4E01\u9999\u916E","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- c("Longitude","Latitude","AI","NPP","POC","MAOC","MBC","MBP","DOC")
lignin <- c("Va","Sa","Vl","Pc","Sl","Vk","Fe","Sk")
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,c("AI","NPP","POC","MAOC","MBC","MBP","DOC")])<0))stop("Unexpected negative measurements.")
d$Location <- factor(d$Location)
d$Lignin <- rowSums(d[,lignin],na.rm=FALSE) # Sigma8; no substitution of non-detects with zero
z <- function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness <- z(-d$AI); d$Lon <- z(d$Longitude); d$Lat <- z(d$Latitude)
for(k in c("NPP","POC","MAOC","MBC","MBP","DOC"))d[[paste0("Z_",k)]]<-z(d[[k]])
d$BG_EMF <- rowMeans(d[,c("Z_POC","Z_MAOC","Z_MBC","Z_MBP")])
# Matched subset for direct comparison of DOC and the plant-derived lignin pool.
a <- droplevels(d[is.finite(d$Lignin),,drop=FALSE]);a$Z_DOC<-z(a$DOC);a$Z_Lignin<-z(a$Lignin)
cat("Common plots:",nrow(d),"; Locations:",nlevels(d$Location),"; complete lignin:",nrow(a),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"
ma <- list(DOC=fit(paste0("Z_DOC ~ Dryness",space),a),Lignin=fit(paste0("Z_Lignin ~ Dryness",space),a))
ref <- min(a$Dryness); xx <- seq(ref,max(a$Dryness),length.out=150)
na <- data.frame(Dryness=xx,Lon=0,Lat=0); nr<-na;nr$Dryness<-ref
pa <- lapply(ma,function(m)cbind(x=xx,contrast(m,X(m,na)-X(m,nr))))
sa <- do.call(rbind,lapply(names(ma),function(k)coefrow(ma[[k]],"Dryness",paste0("a_",k))))
# Panel b: conditional NPP-DOC association; adjusted observed points (conditional residual + fixed prediction).
mb <- fit(paste0("Z_DOC ~ Z_NPP + Dryness",space),d)
xb <- seq(min(d$Z_NPP),max(d$Z_NPP),length.out=150)
nb <- data.frame(Z_NPP=xb,Dryness=0,Lon=0,Lat=0)
pb <- cbind(x=xb,contrast(mb,X(mb,nb)))
nd <- data.frame(Z_NPP=d$Z_NPP,Dryness=0,Lon=0,Lat=0)
yb <- as.numeric(residuals(mb))+contrast(mb,X(mb,nd))$fit
sb <- coefrow(mb,"Z_NPP","b_NPP_DOC")
# Panel c: separate NPP and DOC models, adjusted for Dryness and spatial structure.
# Separate associations do not imply independent or causal effects of NPP/DOC.
responses<-c("POC","MAOC","MBC","MBP"); predictors<-c("NPP","DOC")
sc<-do.call(rbind,lapply(responses,function(y)do.call(rbind,lapply(predictors,function(k){m<-fit(paste0("Z_",y," ~ Z_",k," + Dryness",space),d);cbind(response=y,predictor=k,coefrow(m,paste0("Z_",k),paste("c",y,k,sep="_")))}))))
# Panel d: same response and same samples throughout; NPP excluded from BG_EMF.
forms <- c(paste0("BG_EMF ~ Dryness",space),paste0("BG_EMF ~ Dryness + Z_NPP",space),paste0("BG_EMF ~ Dryness + Z_NPP + Z_DOC",space))
md<-lapply(forms,fit,dat=d); sdtab<-do.call(rbind,lapply(seq_along(md),function(i)coefrow(md[[i]],"Dryness",paste0("d_M",i))))
stat<-rbind(sa,sb,sc[,names(sa)],sdtab)
stat$q_panel_c<-NA_real_; ii<-grepl("^c_",stat$model); stat$q_panel_c[ii]<-p.adjust(stat$p[ii],method="BH")
utils::write.csv(stat,file.path(OUT,"Figure3_coefficients.csv"),row.names=FALSE)
# 3. Editorial graphics: fixed physical coordinates; no patchwork or repeated pages.
# Color system matches Figure 2. Smaller text/axes, shallow strips, no box/grid.
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {
  warning("Times New Roman not found; using Liberation Serif if available, otherwise serif.")
  FONT<-if(any(systemfonts::system_fonts()$family=="Liberation Serif"))"Liberation Serif" else "serif"
}
TEAL<-"#20868A"; GOLD<-"#C18A43"; INK<-"#344C5D"; AX<-"#202020"; ZERO<-"#9B9B9B"
FS<-list(tag=12.5,header=10,axis=9.5,tick=8.5,stat=8.1,legend=8.1)
LW<-list(axis=1.15,tick=0.95,fit=2.05,zero=.8,ci=1.25)
U<-function(x)grid::unit(x,"inches"); N<-function(x)grid::unit(x,"native")
txt<-function(s,x,y,size=FS$tick,col=AX,face="plain",just="centre",rot=0)grid::grid.text(s,x=U(x),y=U(y),just=just,rot=rot,gp=grid::gpar(fontfamily=FONT,fontsize=size,col=col,fontface=face))
seg<-function(x1,y1,x2,y2,col=AX,lwd=LW$axis,lty=1)grid::grid.segments(U(x1),U(y1),U(x2),U(y2),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="butt"))
fmt<-function(x)format(x,trim=TRUE,scientific=FALSE,digits=4)
pfmt<-function(p)if(!is.finite(p))"P = NA" else if(p<.001)"P < 0.001" else sprintf("P = %.3f",p)
rng<-function(x,n=4,zero=FALSE){x<-x[is.finite(x)];if(zero)x<-c(x,0);t<-pretty(range(x),n=n);r<-range(t);list(lim=r+c(-1,1)*diff(r)*.035,ticks=t)}
ln<-function(x,y,col,lty=1,lwd=LW$fit)grid::grid.lines(N(x),N(y),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="round",linejoin="round"))
shade<-function(x,lo,hi,col,alpha=.13)grid::grid.polygon(N(c(x,rev(x))),N(c(lo,rev(hi))),gp=grid::gpar(fill=grDevices::adjustcolor(col,alpha.f=alpha),col=NA))
dots<-function(x,y,col,sz=1.35,filled=TRUE)grid::grid.points(N(x),N(y),pch=21,size=grid::unit(sz,"mm"),gp=grid::gpar(fill=if(filled)grDevices::adjustcolor(col,alpha.f=.82)else "white",col=if(filled)"white"else col,lwd=if(filled).4 else 1.1))
errh<-function(lo,hi,y,col)grid::grid.segments(N(lo),N(y),N(hi),N(y),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
errv<-function(x,lo,hi,col)grid::grid.segments(N(x),N(lo),N(x),N(hi),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
# Exactly four equal-size panels; independent x axes and full room for labels.
XL<-c(.81,3.82); YB<-c(3.04,.64); PW<-2.19; PH<-1.46
headers<-c("Soil carbon availability","Plant\u2013soil C coupling","Carbon dependence","Carbon-related attenuation")
open<-function(i,xlim,ylim,xt,yt,xlab,ylab="",stat="",xl=fmt(xt),yl=fmt(yt)){
  j<-(i-1)%%2+1;k<-(i-1)%/%2+1;x0<-XL[j];y0<-YB[k];hy<-y0+PH+.36
  grid::grid.rect(x=U(x0),y=U(hy),width=U(PW),height=U(.18),just=c("left","centre"),gp=grid::gpar(fill="#E9EFEE",col=NA))
  txt(letters[i],x0-.20,hy,FS$tag,face="bold");txt(headers[i],x0+PW/2,hy,FS$header,face="bold")
  if(nzchar(stat))txt(stat,x0+.01,y0+PH+.145,FS$stat,just=c("left","centre"))
  if(nzchar(ylab))txt(ylab,x0-.57,y0+PH/2,FS$axis,rot=90)
  for(k in seq_along(xt)){p<-x0+PW*(xt[k]-xlim[1])/diff(xlim);seg(p,y0,p,y0-.037,lwd=LW$tick);txt(xl[k],p,y0-.105)}
  for(k in seq_along(yt)){p<-y0+PH*(yt[k]-ylim[1])/diff(ylim);seg(x0-.036,p,x0,p,lwd=LW$tick);txt(yl[k],x0-.065,p,just=c("right","centre"))}
  txt(xlab,x0+PW/2,y0-.265,FS$axis,face="bold")
  grid::pushViewport(grid::viewport(x=U(x0),y=U(y0),width=U(PW),height=U(PH),just=c("left","bottom"),xscale=xlim,yscale=ylim,clip="on"));list(x=x0,y=y0)
}
close<-function(p){grid::popViewport();seg(p$x,p$y,p$x+PW,p$y);seg(p$x,p$y,p$x,p$y+PH)}
A<-rng(unlist(lapply(pa,function(q)c(q$lo,q$hi))),4,TRUE); AXR<-rng(a$Dryness,4)
B<-rng(c(yb,pb$lo,pb$hi),4); BXR<-rng(d$Z_NPP,4)
C<-rng(c(sc$lo,sc$hi),4,TRUE); DD<-rng(c(sdtab$lo,sdtab$hi),4,TRUE)
render<-function(){
  grid::grid.newpage()
  # a: matched DOC and lignin responses anchored at lowest observed dryness.
  p<-open(1,AXR$lim,A$lim,AXR$ticks,A$ticks,"Dryness (standardized)","Change in C score",paste0("DOC: ",pfmt(sa$p[1]),";  \u03A38: ",pfmt(sa$p[2])))
  ln(AXR$lim,c(0,0),ZERO,2,LW$zero)
  for(k in names(pa)){q<-pa[[k]];col<-if(k=="DOC")TEAL else GOLD;shade(q$x,q$lo,q$hi,col,.12)}
  for(k in names(pa)){q<-pa[[k]];col<-if(k=="DOC")TEAL else GOLD;pv<-sa$p[match(paste0("a_",k),sa$model)];ln(q$x,q$fit,col,if(is.finite(pv)&&pv<.05)1 else 2)}
  close(p)
  # b: adjusted observations and model predictions.
  p<-open(2,BXR$lim,B$lim,BXR$ticks,B$ticks,"NPP (standardized)","DOC (standardized)",pfmt(sb$p))
  shade(pb$x,pb$lo,pb$hi,TEAL,.15);dots(d$Z_NPP,yb,TEAL);ln(pb$x,pb$fit,TEAL,if(sb$p<.05)1 else 2);close(p)
  # c: paired forest plot; no significance-by-color ambiguity.
  p<-open(3,C$lim,c(.45,4.55),C$ticks,4:1,"Standardized coefficient (\u03B2)","","",yl=responses)
  ln(c(0,0),c(.45,4.55),ZERO,2,LW$zero)
  for(i in seq_len(nrow(sc))){s<-sc[i,];j<-match(s$response,responses);y<-5-j+if(s$predictor=="NPP") .13 else -.13;col<-if(s$predictor=="NPP")INK else TEAL;errh(s$lo,s$hi,y,col);dots(s$beta,y,col,1.65,filled=s$p<.05)}
  close(p)
  # d: sequential Dryness coefficients and uncertainty, no fabricated attenuation.
  p<-open(4,c(.55,3.45),DD$lim,1:3,DD$ticks,"Sequential models","Dryness coefficient (\u03B2)","Belowground EMF",xl=c("Baseline","+ NPP","+ DOC"))
  ln(c(.55,3.45),c(0,0),ZERO,2,LW$zero);ln(1:3,sdtab$beta,"#A8ABAE",2,1.1)
  for(i in 1:3){col<-if(i==1)INK else TEAL;errv(i,sdtab$lo[i],sdtab$hi[i],col);dots(i,sdtab$beta[i],col,1.85,filled=sdtab$p[i]<.05)}
  close(p)
  # Shared compact legend; line = response in a, point = predictor in c.
  y<-.095;seg(.81,y,.99,y,TEAL,LW$fit);txt("DOC",1.04,y,FS$legend,just=c("left","centre"));seg(1.50,y,1.68,y,GOLD,LW$fit);txt(paste0("\u03A38 lignin (n = ",nrow(a),")"),1.73,y,FS$legend,just=c("left","centre"))
  grid::grid.points(U(3.82),U(y),pch=21,size=grid::unit(1.65,"mm"),gp=grid::gpar(fill=INK,col=INK));txt("NPP",3.91,y,FS$legend,just=c("left","centre"));grid::grid.points(U(4.48),U(y),pch=21,size=grid::unit(1.65,"mm"),gp=grid::gpar(fill=TEAL,col=TEAL));txt("DOC",4.57,y,FS$legend,just=c("left","centre"))
  invisible(NULL)
}
# 4. Export FIRST, before supplementary inference. Each device receives exactly one page.
export<-function(opener){opener();id<-grDevices::dev.cur();on.exit(grDevices::dev.off(id),add=TRUE);render()}
stem<-file.path(OUT,"Figure3_Nature_H1")
export(function()ragg::agg_png(paste0(stem,"_preview.png"),width=WIDTH,height=HEIGHT,units="in",res=300,background="white"))
export(function()ragg::agg_tiff(paste0(stem,"_1200dpi.tiff"),width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white"))
if(capabilities("cairo"))tryCatch(export(function()grDevices::cairo_pdf(paste0(stem,".pdf"),width=WIDTH,height=HEIGHT,family=FONT,bg="white")),error=function(e)warning("PDF export failed: ",conditionMessage(e))) else warning("Cairo unavailable; TIFF and PNG saved.")
cat("\nFigure 3 saved: ",normalizePath(OUT),"\n",sep="")
if(interactive() && .Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(paste0(stem,"_preview.png"))),error=function(e)NULL)
# 5. Supporting checks. Failures here never prevent figure output.
tryCatch({
  supp<-list(coefrow(fit(paste0("Z_Lignin ~ Z_NPP + Dryness",space),a),"Z_NPP","NPP_lignin"))
  sw<-droplevels(d[is.finite(d$SWC),,drop=FALSE]);sw$Z_SWC<-z(sw$SWC)
  supp[[2]]<-coefrow(fit(paste0("Z_DOC ~ Z_NPP + Dryness + Z_SWC",space),sw),"Z_NPP","NPP_DOC_adjust_SWC")
  # Refit main models on 43 lignin-complete plots, keeping the 47-plot standardization for shared variables.
  sub<-droplevels(d[is.finite(d$Lignin),,drop=FALSE]);supp[[3]]<-coefrow(fit(paste0("Z_DOC ~ Z_NPP + Dryness",space),sub),"Z_NPP","NPP_DOC_matched_lignin")
  utils::write.csv(do.call(rbind,supp),file.path(OUT,"Figure3_supporting_checks.csv"),row.names=FALSE)
},error=function(e)warning("Supporting checks unavailable: ",conditionMessage(e)))
if(N_BOOT>0)tryCatch({
  loc<-levels(d$Location); G<-length(loc); boot<-matrix(NA_real_,N_BOOT,3)
  # Resample whole Locations, relabel duplicate draws; fixed original Z scaling.
  for(i in seq_len(N_BOOT)){
    draw<-sample(loc,G,replace=TRUE)
    bb<-do.call(rbind,lapply(seq_along(draw),function(j){s<-d[d$Location==draw[j],,drop=FALSE];s$Location<-paste0("L",j);s}));bb$Location<-factor(bb$Location)
    boot[i,]<-tryCatch(vapply(forms,function(f)unname(lme4::fixef(suppressWarnings(fit(f,bb)))["Dryness"]),numeric(1)),error=function(e)rep(NA_real_,3))
  }
  delta<-cbind(boot[,2]-boot[,1],boot[,3]-boot[,1]); good<-complete.cases(delta)
  if(sum(good)>=max(30,.7*N_BOOT)){
    ci<-apply(delta[good,,drop=FALSE],2,quantile,probs=c(.025,.975))
    utils::write.csv(data.frame(contrast=c("M2-M1","M3-M1"),estimate=sdtab$beta[2:3]-sdtab$beta[1],lo=ci[1,],hi=ci[2,],successful=sum(good),requested=N_BOOT),file.path(OUT,"Figure3_attenuation_bootstrap.csv"),row.names=FALSE)
  }else warning("Too few valid bootstrap replicates; no bootstrap CI reported.")
},error=function(e)warning("Bootstrap unavailable: ",conditionMessage(e)))
writeLines(c(paste("Common n =",nrow(d),"Locations =",nlevels(d$Location)),paste("Matched lignin n =",nrow(a)),paste("Font:",FONT),"N.D. treated as missing; Sigma8 is a standing pool, not an input flux.","a: matched-sample fixed-effect changes relative to minimum observed Dryness; each C variable standardized within this matched sample.","b: partial association, adjusted points remove fitted covariate and random-intercept contributions.","c: separate NPP and DOC models; open symbols P >= 0.05; filled P < 0.05. Wald intervals and nominal P values; interpret multiple tests cautiously.","d: belowground EMF excludes NPP. Coefficient changes are descriptive, not causal mediation.","All models control standardized Lon/Lat and random Location intercept; singular fits flagged in coefficients CSV. Few Locations limit uncertainty estimates.","Bootstrap resamples Locations, uses original standardization and same common sample in all sequential models."),file.path(OUT,"Figure3_notes.txt"),useBytes=TRUE)
message("Figure 3 complete.")
})

})

# ==================== Figure4 ====================
run_figure("Figure4", {
# Figure 4 | Nutrient accessibility limitation hypothesis (H2)
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
set.seed(20261205)
message("Figure 4 | Nutrient accessibility | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else file.choose()
}
if(!file.exists(DATA_FILE)) stop("Workbook not found.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure4_H2_supplemented_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,TN=64L,TP=66L,DIP=69L,POC=71L,MAOC=72L,NO2=76L,MBC=79L,NO3=80L,NH4=81L,MBP=82L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u5168\u6C2E%","\u5168\u78F7\u542B\u91CFg/kg","\u6EB6\u89E3\u6027\u65E0\u673A\u78F7\u542B\u91CFmg/kg","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u4E9A\u785D\u6C2E\u542B\u91CFmg/kg","MBC\u542B\u91CF(mg/kg)","\u785D\u6001\u6C2E\u542B\u91CFmg/kg","\u94F5\u6001\u6C2E\u542B\u91CFmg/kg","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- measures
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,setdiff(measures,c("Longitude","Latitude"))])<0))stop("Unexpected negative measurements.")
d$Location <- factor(d$Location)
# DIN sums the three measured inorganic N concentrations (mg/kg as N, as labelled).
# No ratios with TN: the workbook includes zero TN values.
d$DIN <- d$NO2+d$NO3+d$NH4
z <- function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness <- z(-d$AI); d$Lon <- z(d$Longitude); d$Lat <- z(d$Latitude)
for(k in c("SWC","DIN","DIP","TN","TP","NPP","POC","MAOC","MBC","MBP"))d[[paste0("Z_",k)]]<-z(d[[k]])
# Same equal-dimension EMF definition as Figure 2; no DIN, DIP or SWC in response.
d$EMF <- (d$Z_NPP + (d$Z_POC+d$Z_MAOC)/2 + (d$Z_MBC+d$Z_MBP)/2)/3
cat("Common plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"
# Panel a: standardized climate effects on measured water and inorganic pools.
vars <- c("SWC","DIN","DIP")
ma <- setNames(lapply(vars,function(k)fit(paste0("Z_",k," ~ Dryness",space),d)),vars)
sa <- do.call(rbind,lapply(vars,function(k)cbind(variable=k,coefrow(ma[[k]],"Dryness",paste0("a_",k)))))
# Panel b: water-pool coupling conditional on dryness, the corresponding total nutrient,
# longitude, latitude and Location. Concentrations are proxies, not uptake rates.
nutrients <- c("DIN","DIP"); totals <- c(DIN="TN",DIP="TP")
mb <- setNames(lapply(nutrients,function(k)fit(paste0("Z_",k," ~ Z_SWC + Dryness + Z_",totals[k],space),d)),nutrients)
xb <- seq(min(d$Z_SWC),max(d$Z_SWC),length.out=150)
nb <- data.frame(Z_SWC=xb,Dryness=0,Z_TN=0,Z_TP=0,Lon=0,Lat=0)
nref <- nb; nref$Z_SWC <- 0
pb <- lapply(mb,function(m)cbind(x=xb,contrast(m,X(m,nb)-X(m,nref))))
sb <- do.call(rbind,lapply(nutrients,function(k)cbind(variable=k,coefrow(mb[[k]],"Z_SWC",paste0("b_",k)))))
# Panel c: does water availability change the nutrient-EMF association?
# One interaction per model to limit complexity, adjusted for the other nutrient.
other <- c(DIN="DIP",DIP="DIN")
mc <- setNames(lapply(nutrients,function(k)fit(paste0("EMF ~ Z_SWC * Z_",k," + Z_",other[k]," + Dryness",space),d)),nutrients)
pc <- lapply(nutrients,function(k){
  nd0<-data.frame(Z_SWC=xb,Z_DIN=0,Z_DIP=0,Dryness=0,Lon=0,Lat=0)
  nd1<-nd0;nd1[[paste0("Z_",k)]]<-1
  cbind(x=xb,contrast(mc[[k]],X(mc[[k]],nd1)-X(mc[[k]],nd0)))
});names(pc)<-nutrients
sc<-do.call(rbind,lapply(nutrients,function(k)cbind(variable=k,coefrow(mc[[k]],paste0("Z_SWC:Z_",k),paste0("c_",k)))))
# Panel d: same-response, same-sample sequential coefficients; descriptive, not mediation.
forms<-c(paste0("EMF ~ Dryness",space),paste0("EMF ~ Dryness + Z_SWC",space),paste0("EMF ~ Dryness + Z_SWC + Z_DIN + Z_DIP",space))
md<-lapply(forms,fit,dat=d)
sdtab<-do.call(rbind,lapply(seq_along(md),function(i)cbind(variable="Dryness",coefrow(md[[i]],"Dryness",paste0("d_M",i)))))
stat<-rbind(sa,sb,sc,sdtab)
stat$q_within_panel<-ave(stat$p,substr(stat$model,1,1),FUN=function(x)p.adjust(x,method="BH"))
utils::write.csv(stat,file.path(OUT,"Figure4_coefficients.csv"),row.names=FALSE)
# 3. Editorial graphics: fixed physical coordinates; no patchwork or repeated pages.
# Color system matches Figure 2. Smaller text/axes, shallow strips, no box/grid.
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {
  warning("Times New Roman not found; using Liberation Serif if available, otherwise serif.")
  FONT<-if(any(systemfonts::system_fonts()$family=="Liberation Serif"))"Liberation Serif" else "serif"
}
TEAL<-"#20868A"; GOLD<-"#C18A43"; BLUE<-"#4077A4"; INK<-"#344C5D"; AX<-"#202020"; ZERO<-"#9B9B9B"
FS<-list(tag=12.5,header=9.8,axis=9.3,tick=8.5,stat=7.7,legend=8.3)
LW<-list(axis=1.15,tick=0.95,fit=2.05,zero=.8,ci=1.25)
U<-function(x)grid::unit(x,"inches"); N<-function(x)grid::unit(x,"native")
txt<-function(s,x,y,size=FS$tick,col=AX,face="plain",just="centre",rot=0)grid::grid.text(s,x=U(x),y=U(y),just=just,rot=rot,gp=grid::gpar(fontfamily=FONT,fontsize=size,col=col,fontface=face))
seg<-function(x1,y1,x2,y2,col=AX,lwd=LW$axis,lty=1)grid::grid.segments(U(x1),U(y1),U(x2),U(y2),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="butt"))
fmt<-function(x)format(x,trim=TRUE,scientific=FALSE,digits=4)
pfmt<-function(p)if(!is.finite(p))"P = NA" else if(p<.001)"P < 0.001" else sprintf("P = %.3f",p)
rng<-function(x,n=4,zero=FALSE){x<-x[is.finite(x)];if(zero)x<-c(x,0);t<-pretty(range(x),n=n);r<-range(t);list(lim=r+c(-1,1)*diff(r)*.035,ticks=t)}
ln<-function(x,y,col,lty=1,lwd=LW$fit)grid::grid.lines(N(x),N(y),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="round",linejoin="round"))
shade<-function(x,lo,hi,col,alpha=.13)grid::grid.polygon(N(c(x,rev(x))),N(c(lo,rev(hi))),gp=grid::gpar(fill=grDevices::adjustcolor(col,alpha.f=alpha),col=NA))
dots<-function(x,y,col,sz=1.35,filled=TRUE)grid::grid.points(N(x),N(y),pch=21,size=grid::unit(sz,"mm"),gp=grid::gpar(fill=if(filled)grDevices::adjustcolor(col,alpha.f=.82)else "white",col=if(filled)"white"else col,lwd=if(filled).4 else 1.1))
errh<-function(lo,hi,y,col)grid::grid.segments(N(lo),N(y),N(hi),N(y),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
errv<-function(x,lo,hi,col)grid::grid.segments(N(x),N(lo),N(x),N(hi),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
# Exactly four equal-size panels; independent x axes and full room for labels.
XL<-c(.81,3.82); YB<-c(3.04,.64); PW<-2.19; PH<-1.46
headers<-c("Resource responses","Water\u2013nutrient coupling","Moisture dependence","Nutrient-related attenuation")
open<-function(i,xlim,ylim,xt,yt,xlab,ylab="",stat="",xl=fmt(xt),yl=fmt(yt)){
  j<-(i-1)%%2+1;k<-(i-1)%/%2+1;x0<-XL[j];y0<-YB[k];hy<-y0+PH+.36
  grid::grid.rect(x=U(x0),y=U(hy),width=U(PW),height=U(.18),just=c("left","centre"),gp=grid::gpar(fill="#F2ECE3",col=NA))
  txt(letters[i],x0-.20,hy,FS$tag,face="bold");txt(headers[i],x0+PW/2,hy,FS$header,face="bold")
  if(nzchar(stat))txt(stat,x0+.01,y0+PH+.145,FS$stat,just=c("left","centre"))
  if(nzchar(ylab))txt(ylab,x0-.57,y0+PH/2,FS$axis,rot=90)
  for(k in seq_along(xt)){p<-x0+PW*(xt[k]-xlim[1])/diff(xlim);seg(p,y0,p,y0-.037,lwd=LW$tick);txt(xl[k],p,y0-.105)}
  for(k in seq_along(yt)){p<-y0+PH*(yt[k]-ylim[1])/diff(ylim);seg(x0-.036,p,x0,p,lwd=LW$tick);txt(yl[k],x0-.065,p,just=c("right","centre"))}
  txt(xlab,x0+PW/2,y0-.265,FS$axis,face="bold")
  grid::pushViewport(grid::viewport(x=U(x0),y=U(y0),width=U(PW),height=U(PH),just=c("left","bottom"),xscale=xlim,yscale=ylim,clip="on"));list(x=x0,y=y0)
}
close<-function(p){grid::popViewport();seg(p$x,p$y,p$x+PW,p$y);seg(p$x,p$y,p$x,p$y+PH)}
# All effects are estimated from observed data. No artificial curves or points.
COL<-c(SWC=BLUE,DIN=TEAL,DIP=GOLD)
A<-rng(c(sa$lo,sa$hi),4,TRUE); B<-rng(unlist(lapply(pb,function(q)c(q$lo,q$hi))),4,TRUE)
C<-rng(unlist(lapply(pc,function(q)c(q$lo,q$hi))),4,TRUE); DD<-rng(c(sdtab$lo,sdtab$hi),4,TRUE); WX<-rng(d$Z_SWC,4)
render<-function(){
  grid::grid.newpage()
  p<-open(1,A$lim,c(.45,3.55),A$ticks,3:1,"Dryness coefficient (\u03B2)","","Adjusted effects",yl=vars)
  ln(c(0,0),c(.45,3.55),ZERO,2,LW$zero)
  for(i in 1:3){s<-sa[i,];y<-4-i;col<-COL[[s$variable]];errh(s$lo,s$hi,y,col);dots(s$beta,y,col,1.8,filled=s$p<.05)}
  close(p)
  p<-open(2,WX$lim,B$lim,WX$ticks,B$ticks,"SWC (standardized)","Change in nutrient score",paste0("N: ",pfmt(sb$p[1]),"; P: ",pfmt(sb$p[2])))
  ln(WX$lim,c(0,0),ZERO,2,LW$zero)
  for(k in nutrients){q<-pb[[k]];shade(q$x,q$lo,q$hi,COL[[k]],.12)}
  for(k in nutrients){q<-pb[[k]];pv<-sb$p[match(k,sb$variable)];ln(q$x,q$fit,COL[[k]],if(pv<.05)1 else 2)}
  close(p)
  p<-open(3,WX$lim,C$lim,WX$ticks,C$ticks,"SWC (standardized)","Nutrient\u2013EMF slope (\u03B2)",paste0("N \u00D7 SWC: ",pfmt(sc$p[1]),"; P \u00D7 SWC: ",pfmt(sc$p[2])))
  ln(WX$lim,c(0,0),ZERO,2,LW$zero)
  for(k in nutrients){q<-pc[[k]];shade(q$x,q$lo,q$hi,COL[[k]],.12)}
  # Line type in c represents interaction significance, not simple-slope significance.
  for(k in nutrients){q<-pc[[k]];pv<-sc$p[match(k,sc$variable)];ln(q$x,q$fit,COL[[k]],if(pv<.05)1 else 2)}
  close(p)
  p<-open(4,c(.55,3.45),DD$lim,1:3,DD$ticks,"Sequential models","Dryness coefficient (\u03B2)","Ecosystem multifunctionality",xl=c("Baseline","+ SWC","+ N, P"))
  ln(c(.55,3.45),c(0,0),ZERO,2,LW$zero);ln(1:3,sdtab$beta,"#A8ABAE",2,1.1)
  for(i in 1:3){col<-c(INK,BLUE,GOLD)[i];errv(i,sdtab$lo[i],sdtab$hi[i],col);dots(i,sdtab$beta[i],col,1.85,filled=sdtab$p[i]<.05)}
  close(p)
  # Shared legend for resource identity; no sample-size text anywhere in the figure.
  y<-.14;seg(1.10,y,1.29,y,BLUE,LW$fit);txt("Soil water (SWC)",1.35,y,FS$legend,just=c("left","centre"))
  seg(2.86,y,3.05,y,TEAL,LW$fit);txt("Inorganic N (DIN)",3.11,y,FS$legend,just=c("left","centre"))
  seg(4.56,y,4.75,y,GOLD,LW$fit);txt("Inorganic P (DIP)",4.81,y,FS$legend,just=c("left","centre"))
  invisible(NULL)
}
# 4. Export FIRST, before supplementary inference. Each device receives exactly one page.
export<-function(opener){opener();id<-grDevices::dev.cur();on.exit(grDevices::dev.off(id),add=TRUE);render()}
stem<-file.path(OUT,"Figure4_Nature_H2")
export(function()ragg::agg_png(paste0(stem,"_preview.png"),width=WIDTH,height=HEIGHT,units="in",res=300,background="white"))
export(function()ragg::agg_tiff(paste0(stem,"_1200dpi.tiff"),width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white"))
if(capabilities("cairo"))tryCatch(export(function()grDevices::cairo_pdf(paste0(stem,".pdf"),width=WIDTH,height=HEIGHT,family=FONT,bg="white")),error=function(e)warning("PDF export failed: ",conditionMessage(e))) else warning("Cairo unavailable; TIFF and PNG saved.")
cat("\nFigure 4 saved: ",normalizePath(OUT),"\n",sep="")
if(interactive() && .Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(paste0(stem,"_preview.png"))),error=function(e)NULL)
writeLines(c(paste("Common plots:",nrow(d),"Locations:",nlevels(d$Location)),paste("Font:",FONT),"DIN = NO2-N + NO3-N + NH4-N; DIP is measured dissolved inorganic P. These concentrations do not quantify uptake flux.","a: standardized dryness effects; b: conditional water association after adjustment for corresponding total N or P and dryness. Predictions relative to mean SWC.","c: conditional nutrient slopes at observed soil moisture levels; dashed curves indicate non-significant interaction, not non-significant slopes at every SWC value.","d: sequential coefficient estimates on identical samples; not causal mediation or measured attenuation unless contrasts support it.","All models control Lon/Lat and Location random intercept; singular fits flagged in CSV. Wald uncertainty and nominal P values with only 10 Locations require caution. Filled points denote nominal P < 0.05."),file.path(OUT,"Figure4_notes.txt"),useBytes=TRUE)
message("Figure 4 complete.")
# 5. Supplementary inference. Main figure already exported; failures here
#    must not prevent use of the original four-panel Figure 4.
supplement <- function() {
  # J-N: exact roots of (b0+b1*w)^2 - zcrit^2 Var(b0+b1*w) = 0.
  # Same pointwise normal-Wald convention as the original main figure.
  # No extrapolation beyond the observed SWC range. No multiple-testing
  # adjustment across the continuum; interpret as conditional associations.
  zcrit <- qnorm(.975)
  obs <- range(d$Z_SWC)
  raw_swc <- function(w) mean(d$SWC)+sd(d$SWC)*w
  jn_one <- function(m,k) {
    nm <- paste0("Z_",k); im <- paste0("Z_SWC:Z_",k)
    b <- lme4::fixef(m)[c(nm,im)]; V <- as.matrix(vcov(m))[c(nm,im),c(nm,im)]
    a <- unname(b[2]^2-zcrit^2*V[2,2]); bb <- unname(2*(b[1]*b[2]-zcrit^2*V[1,2])); cc <- unname(b[1]^2-zcrit^2*V[1,1])
    # polyroot handles quadratic and linear cases; trim numerical zero terms.
    coeff <- c(cc,bb,a); tol <- 1e-12*max(1,abs(coeff))
    while(length(coeff)>1 && abs(tail(coeff,1))<=tol) coeff<-head(coeff,-1)
    roots <- if(length(coeff)>1) polyroot(coeff) else complex(0)
    roots <- sort(unique(Re(roots[abs(Im(roots))<1e-7])))
    roots <- roots[is.finite(roots)&roots>obs[1]&roots<obs[2]]
    bounds <- sort(unique(c(obs,roots)))
    mid <- (head(bounds,-1)+tail(bounds,-1))/2
    M <- cbind(1,mid); f <- drop(M%*%b); se <- sqrt(pmax(0,rowSums((M%*%V)*M)))
    status <- ifelse(f-zcrit*se>0,"Positive",ifelse(f+zcrit*se<0,"Negative","Not significant"))
    tab <- data.frame(nutrient=k,SWC_z_from=head(bounds,-1),SWC_z_to=tail(bounds,-1),SWC_original_from=raw_swc(head(bounds,-1)),SWC_original_to=raw_swc(tail(bounds,-1)),association=status)
    list(roots=roots,intervals=tab)
  }
  jn <- setNames(lapply(nutrients,function(k)jn_one(mc[[k]],k)),nutrients)
  jntab <- do.call(rbind,lapply(jn,function(v)v$intervals))
  utils::write.csv(jntab,file.path(OUT,"Figure4_JN_intervals.csv"),row.names=FALSE)
  # Leave one Location out. Preserve the original full-data scaling so that
  # all interaction coefficients remain directly comparable. Do not change
  # the model formula or select a different model based on significance.
  get_int <- function(m,k,label) coefrow(m,paste0("Z_SWC:Z_",k),label)
  safe_int <- function(dat,k,label) {
    tryCatch(get_int(suppressWarnings(fit(formula(mc[[k]]),dat)),k,label),
      error=function(e)data.frame(model=label,term=paste0("Z_SWC:Z_",k),beta=NA_real_,lo=NA_real_,hi=NA_real_,p=NA_real_,singular=NA,n=nrow(dat)))
  }
  loc <- levels(d$Location)
  loo <- do.call(rbind,lapply(nutrients,function(k){
    base<-cbind(nutrient=k,omitted="None",get_int(mc[[k]],k,"Full model"))
    out<-lapply(loc,function(g){dd<-droplevels(d[d$Location!=g,,drop=FALSE]);cbind(nutrient=k,omitted=g,safe_int(dd,k,g))})
    rbind(base,do.call(rbind,out))
  }))
  utils::write.csv(loo,file.path(OUT,"Figure4_Location_leave_one_out.csv"),row.names=FALSE)
  # Supplementary graphics: a/b exact J-N regions; c/d Location sensitivity.
  # All lines, intervals, and rug marks use observed data/model estimates.
  # The narrow colored strip encodes pointwise significance, not raw data.
  sw <- 6.2; sh <- 6.0
  SXL<-c(.81,3.82); SYB<-c(3.86,.65); SPW<-2.19; SPH<-1.66; LPH<-2.22
  sheaders<-c("Nitrogen: J\u2013N interval","Phosphorus: J\u2013N interval","Nitrogen: Location sensitivity","Phosphorus: Location sensitivity")
  sopen <- function(i,xlim,ylim,xt,yt,xlab,ylab="",note="",xl=fmt(xt),yl=fmt(yt)) {
    j<-(i-1)%%2+1; k<-(i-1)%/%2+1; x0<-SXL[j];y0<-SYB[k];h<-if(i<=2)SPH else LPH;hy<-y0+h+.30
    grid::grid.rect(x=U(x0),y=U(hy),width=U(SPW),height=U(.18),just=c("left","centre"),gp=grid::gpar(fill="#F2ECE3",col=NA))
    txt(letters[i],x0-.20,hy,FS$tag,face="bold");txt(sheaders[i],x0+SPW/2,hy,9.0,face="bold")
    if(nzchar(note))txt(note,x0+.01,y0+h+.12,7.1,just=c("left","centre"))
    if(nzchar(ylab))txt(ylab,x0-.57,y0+h/2,FS$axis,rot=90)
    for(t in seq_along(xt)){p<-x0+SPW*(xt[t]-xlim[1])/diff(xlim);seg(p,y0,p,y0-.037,lwd=LW$tick);txt(xl[t],p,y0-.105)}
    for(t in seq_along(yt)){p<-y0+h*(yt[t]-ylim[1])/diff(ylim);if(i<=2)seg(x0-.036,p,x0,p,lwd=LW$tick);txt(yl[t],x0-.065,p,size=if(i<=2)FS$tick else 7.0,just=c("right","centre"),face=if(i>2 && yl[t]=="Full model")"bold"else"plain")}
    txt(xlab,x0+SPW/2,y0-.265,FS$axis,face="bold")
    grid::pushViewport(grid::viewport(x=U(x0),y=U(y0),width=U(SPW),height=U(h),just=c("left","bottom"),xscale=xlim,yscale=ylim,clip="on"));list(x=x0,y=y0,h=h)
  }
  sclose <- function(p){grid::popViewport();seg(p$x,p$y,p$x+SPW,p$y);seg(p$x,p$y,p$x,p$y+p$h)}
  render_s <- function(){
    grid::grid.newpage()
    # Same y-scale for the two conditional slopes, and for both LOO panels.
    yy <- rng(unlist(lapply(pc,function(q)c(q$lo,q$hi))),4,TRUE)
    dy <- diff(yy$lim); yy$lim[1]<-yy$lim[1]-.15*dy
    xx <- rng(c(loo$lo,loo$hi),4,TRUE)
    for(i in 1:2){
      k<-nutrients[i]; q<-pc[[k]]; col<-COL[[k]]; jj<-jn[[k]]
      p<-sopen(i,WX$lim,yy$lim,WX$ticks,yy$ticks,"SWC (standardized)",if(i==1)"Nutrient\u2013EMF slope (\u03B2)"else"", "Pointwise 95% confidence intervals")
      ln(WX$lim,c(0,0),ZERO,2,LW$zero)
      shade(q$x,q$lo,q$hi,col,.15)
      ln(q$x,q$fit,col,1,LW$fit)
      for(w in jj$roots)ln(c(w,w),c(yy$lim[1],yy$lim[2]),"#A8ABAE",3,.65)
      # Significance strip (positive/negative direction indicated by slope).
      ystrip<-yy$lim[1]+.073*dy
      for(j in seq_len(nrow(jj$intervals))){v<-jj$intervals[j,];ln(c(v$SWC_z_from,v$SWC_z_to),rep(ystrip,2),if(v$association=="Not significant")"#D5D5D5"else col,1,3.2)}
      grid::grid.segments(N(d$Z_SWC),N(rep(yy$lim[1]+.014*dy,nrow(d))),N(d$Z_SWC),N(rep(yy$lim[1]+.045*dy,nrow(d))),gp=grid::gpar(col="#777777",lwd=.6))
      sclose(p)
    }
    for(i in 1:2){
      k<-nutrients[i]; col<-COL[[k]]; tab<-loo[loo$nutrient==k,,drop=FALSE]; n<-nrow(tab); ypos<-rev(seq_len(n)); lab<-ifelse(tab$omitted=="None","Full model",tab$omitted)
      p<-sopen(i+2,xx$lim,c(.45,n+.55),xx$ticks,ypos,"SWC \u00D7 nutrient (\u03B2)","","One Location omitted per refit",yl=lab)
      ln(c(0,0),c(.45,n+.55),ZERO,2,LW$zero)
      if(is.finite(tab$beta[1]))ln(rep(tab$beta[1],2),c(.45,n+.55),col,3,.9)
      for(j in seq_len(n))if(all(is.finite(c(tab$lo[j],tab$hi[j],tab$beta[j])))){
        errh(tab$lo[j],tab$hi[j],ypos[j],if(j==1)col else "#79858A")
        dots(tab$beta[j],ypos[j],if(j==1)col else "#79858A",if(j==1)1.9 else 1.35,filled=j==1)
      }
      sclose(p)
    }
    seg(.86,.17,1.06,.17,TEAL,3.2);txt("Significant (P < 0.05)",1.12,.17,7.5,just=c("left","centre"))
    seg(2.55,.17,2.75,.17,"#D5D5D5",3.2);txt("Not significant",2.81,.17,7.5,just=c("left","centre"))
    seg(4.05,.17,4.25,.17,"#79858A",1.1);txt("Location refit, 95% CI",4.31,.17,7.5,just=c("left","centre"))
  }
  export_s <- function(opener){opener();id<-grDevices::dev.cur();on.exit(grDevices::dev.off(id),add=TRUE);render_s()}
  st<-file.path(OUT,"Figure4_S_JN_Location")
  export_s(function()ragg::agg_png(paste0(st,"_preview.png"),width=sw,height=sh,units="in",res=300,background="white"))
  export_s(function()ragg::agg_tiff(paste0(st,"_1200dpi.tiff"),width=sw,height=sh,units="in",res=DPI,compression="lzw",background="white"))
  if(capabilities("cairo"))tryCatch(export_s(function()grDevices::cairo_pdf(paste0(st,".pdf"),width=sw,height=sh,family=FONT,bg="white")),error=function(e)warning("Supplement PDF: ",conditionMessage(e)))
  # Cluster bootstrap: sample whole Locations, with replacement, preserving
  # all plots within each sampled cluster; relabel repeated clusters.
  # Fixed scaling, paired draws for N/P and all d models. Percentile CIs only.
  # With ten Locations, these are sensitivity checks, not definitive inference.
  B_BOOT<-499L  # set 0 to skip after the main and supplementary figures exist
  if(B_BOOT>0L){
    set.seed(20261205); message("Figure 4: Location bootstrap (",B_BOOT," draws)")
    boot <- matrix(NA_real_,B_BOOT,5,dimnames=list(NULL,c("DIN_interaction","DIP_interaction","SWC_minus_base","NP_minus_SWC","NP_minus_base")))
    for(i in seq_len(B_BOOT)){
      draw<-sample(loc,length(loc),replace=TRUE)
      dd<-do.call(rbind,lapply(seq_along(draw),function(j){a<-d[d$Location==draw[j],,drop=FALSE];a$Location<-paste0("Boot",j);a}))
      dd$Location<-factor(dd$Location)
      for(k in nutrients)boot[i,paste0(k,"_interaction")]<-safe_int(dd,k,"bootstrap")$beta
      db<-vapply(forms,function(f)tryCatch(unname(lme4::fixef(suppressWarnings(fit(f,dd)))["Dryness"]),error=function(e)NA_real_),numeric(1))
      boot[i,3:5]<-c(db[2]-db[1],db[3]-db[2],db[3]-db[1])
      if(i%%100L==0L)message("Bootstrap: ",i,"/",B_BOOT)
    }
    point<-c(sc$beta[match(nutrients,sc$variable)],sdtab$beta[2]-sdtab$beta[1],sdtab$beta[3]-sdtab$beta[2],sdtab$beta[3]-sdtab$beta[1])
    bt<-do.call(rbind,lapply(seq_len(ncol(boot)),function(j){v<-boot[,j];v<-v[is.finite(v)];ci<-if(length(v)>=.8*B_BOOT)quantile(v,c(.025,.975),names=FALSE)else c(NA,NA);data.frame(term=colnames(boot)[j],estimate=point[j],lo=ci[1],hi=ci[2],successful=length(v),attempted=B_BOOT)}))
    utils::write.csv(bt,file.path(OUT,"Figure4_Location_bootstrap.csv"),row.names=FALSE)
  }
  writeLines(c("Johnson\u2013Neyman: exact roots of pointwise normal-Wald 95% intervals; restricted to observed SWC. The original SWC unit is unchanged from Excel. Colored bars denote intervals excluding zero, not multiplicity-adjusted inference. Rug marks show individual plots.","Leave-one-Location-out: identical formulas and original full-sample scaling. Empty estimates indicate failed fits; singular fits are flagged in CSV.","Cluster bootstrap: resample whole Locations with replacement, relabel duplicated clusters, preserve fixed scaling. Paired draws for sequential-model coefficient differences; report percentile intervals if at least 80% of draws succeed. Few Locations limit inference. Positive coefficient differences indicate movement toward zero only when baseline coefficient is negative; no causal mediation claim."),file.path(OUT,"Figure4_supplement_notes.txt"),useBytes=TRUE)
  print(jntab,row.names=FALSE)
  message("Figure 4 supplementary analysis complete.")
}
tryCatch(supplement(),error=function(e)warning("Main Figure 4 is saved. Supplement failed: ",conditionMessage(e)))
})

})

# ==================== Figure5 ====================
run_figure("Figure5", {
# Figure 5 REVISED | Microbial functional strategy shifts (H3)
# Exact workbook-specific edition; 2026-12-05. No sheet/column menus.
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
YAS_NAME <- basename(YAS_DATA_FILE)
YAS_FILE <- YAS_DATA_FILE # optional full path; if not found, select this exact workbook
YAS_SHEET <- "YAS_Necromass_74sites"
YAS_ID <- "Plot"
YAS_COL <- c(Y="Y_TPM_sum", A="A_TPM_sum", S="S_TPM_sum")
set.seed(20261205)
message("Figure 5 REVISED | Exact YAS workbook | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else file.choose()
}
if(!file.exists(DATA_FILE)) stop("Workbook not found.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure5_Revised_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,TN=64L,TP=66L,DIP=69L,POC=71L,MAOC=72L,DOC=73L,NO2=76L,MBC=79L,NO3=80L,NH4=81L,MBP=82L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u5168\u6C2E%","\u5168\u78F7\u542B\u91CFg/kg","\u6EB6\u89E3\u6027\u65E0\u673A\u78F7\u542B\u91CFmg/kg","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u6837\u54C1\u4E2DDOC\u542B\u91CF(mg/kg)","\u4E9A\u785D\u6C2E\u542B\u91CFmg/kg","MBC\u542B\u91CF(mg/kg)","\u785D\u6001\u6C2E\u542B\u91CFmg/kg","\u94F5\u6001\u6C2E\u542B\u91CFmg/kg","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- measures
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,setdiff(measures,c("Longitude","Latitude"))])<0))stop("Unexpected negative measurements.")
# Exact plot-level YAS workbook; do not choose a sheet from the plant-soil table.
if(!nzchar(YAS_FILE)){
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desks <- unique(c(dirname(DATA_FILE),file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desks,YAS_NAME)
  hit <- candidates[file.exists(candidates)]
  YAS_FILE <- if(length(hit)) hit[1] else {message("Select: ",YAS_NAME);file.choose()}
}
if(!file.exists(YAS_FILE))stop("YAS workbook not found.")
if(identical(normalizePath(YAS_FILE),normalizePath(DATA_FILE)))stop("Select the separate 74-site YAS workbook, not the plant-soil workbook.")
if(!YAS_SHEET %in% readxl::excel_sheets(YAS_FILE))stop("Incorrect YAS workbook: required sheet YAS_Necromass_74sites is absent. Select the uploaded (2).xlsx file.")
yas <- as.data.frame(readxl::read_excel(YAS_FILE,sheet=YAS_SHEET,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
needed <- c(YAS_ID,unname(YAS_COL),"P_cycling")
if(!all(needed %in% names(yas)))stop("YAS columns missing: ",paste(setdiff(needed,names(yas)),collapse=", "))
key <- function(x)toupper(trimws(as.character(x)))
y <- data.frame(ID=key(yas[[YAS_ID]]),Y=num(yas[[YAS_COL[["Y"]]]],"Y"),A=num(yas[[YAS_COL[["A"]]]],"A"),S=num(yas[[YAS_COL[["S"]]]],"S"),Pcycle=num(yas[["P_cycling"]],"P_cycling"),stringsAsFactors=FALSE)
y <- y[!is.na(y$ID)&nzchar(y$ID),,drop=FALSE]
message("YAS workbook: ",basename(YAS_FILE)," | sheet: ",YAS_SHEET," | unique rows: ",nrow(y))
if(anyDuplicated(y$ID))stop("Duplicate YAS plot IDs: resolve sequencing repeats before analysis; no automatic aggregation.")
if(anyDuplicated(key(d$Plot)))stop("Number Plot is not unique across Locations; use a verified matching key.")
if(any(as.matrix(y[,c("Y","A","S")])<0,na.rm=TRUE))stop("Negative TPM values.")
m<-match(key(d$Plot),y$ID); d$Y<-y$Y[m];d$A<-y$A[m];d$S<-y$S[m];d$Pcycle<-y$Pcycle[m]
valid<-complete.cases(d[,c("Y","A","S","Pcycle")]) & d$Y>0 & d$A>0 & d$S>0 & d$Pcycle>0
utils::write.csv(d[!valid,c("Location","Plot","Y","A","S","Pcycle")],file.path(OUT,"YAS_unmatched_or_nonpositive.csv"),row.names=FALSE)
d<-d[valid,,drop=FALSE]
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient matched positive YAS plots. Check IDs, TPM and sample matching.")
d$Location<-factor(d$Location)
d$DIN<-d$NO2+d$NO3+d$NH4
z<-function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness<-z(-d$AI);d$Lon<-z(d$Longitude);d$Lat<-z(d$Latitude)
for(k in c("SWC","DIN","DIP","NPP","DOC","POC","MAOC","MBC","MBP"))d[[paste0("Z_",k)]]<-z(d[[k]])

# Same common sample for all main panels. Log TPM is relative gene abundance,
# not absolute abundance, measured allocation, or realized physiological rates.
d$logY<-log(d$Y); d$logA<-log(d$A); d$logS<-log(d$S); d$logP<-log(d$Pcycle)
for(k in c("Y","A","S","P")) d[[paste0("Zlog",k)]]<-z(d[[paste0("log",k)]])
# Orthonormal log-ratio basis for the three positive YAS TPM components.
# B1 > 0: S and A jointly enriched relative to Y.
# B2 > 0: S enriched relative to A. Orthogonal basis does NOT guarantee
# empirical uncorrelatedness. Both are included jointly and checked for VIF.
d$B1raw<-sqrt(2/3)*((d$logS+d$logA)/2-d$logY)
d$B2raw<-(d$logS-d$logA)/sqrt(2)
d$B1<-z(d$B1raw); d$B2<-z(d$B2raw)
d$SY<-z(d$logS-d$logY); d$AY<-z(d$logA-d$logY)
funcs<-c("POC","MAOC","MBC","MBP")
d$BG_EMF<-rowMeans(d[,paste0("Z_",funcs)])
write_out<-function(x,name)utils::write.csv(x,file.path(OUT,name),row.names=FALSE,fileEncoding="UTF-8")
write_out(d,"Figure5_matched_plots.csv")
cat("Matched plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"

# a: distinguish individual TPM responses rather than inferring them from ratios.
# Standardized slopes comparable across the three response variables.
abc<-c("Y","A","S")
sa<-do.call(rbind,lapply(abc,function(k){m<-fit(paste0("Zlog",k," ~ Dryness",space),d);cbind(variable=k,coefrow(m,"Dryness",paste0("a_",k)))}))
sa$q<-p.adjust(sa$p,"BH")
write_out(sa,"a_strategy_TPM_effects.csv")
# b: phosphorus-specific functional potential (broad P cycling, not P uptake).
# Directly tests whether moisture changes the DIP association with P gene potential.
mb<-fit(paste0("ZlogP ~ Z_SWC * Z_DIP + Z_DIN + Dryness",space),d)
sb<-coefrow(mb,"Z_SWC:Z_DIP","b_Pcycle_interaction")
xb<-seq(min(d$Z_SWC),max(d$Z_SWC),length.out=240)
nd<-data.frame(Z_SWC=xb,Z_DIP=0,Z_DIN=0,Dryness=0,Lon=0,Lat=0)
nd1<-nd;nd1$Z_DIP<-1
pb<-cbind(x=xb,contrast(mb,X(mb,nd1)-X(mb,nd)))
write_out(sb,"b_Pcycling_interaction.csv");write_out(pb,"b_conditional_DIP_slopes.csv")
# c: two orthogonal-coordinate balances in the same model, so their slopes
# are conditional on the other balance. Environment matches the previous c.
# Orthogonal coordinate construction avoids a shared denominator representation,
# but remaining sample collinearity is measured explicitly.
bal<-c("B1","B2")
cmods<-setNames(lapply(funcs,function(f)fit(paste0("Z_",f," ~ B1 + B2 + Dryness + Z_SWC + Z_DIN + Z_DIP",space),d)),funcs)
sc<-do.call(rbind,lapply(funcs,function(f)do.call(rbind,lapply(bal,function(k)cbind(function_name=f,variable=k,coefrow(cmods[[f]],k,paste0("c_",f,"_",k)))))))
sc$q<-p.adjust(sc$p,"BH");write_out(sc,"c_joint_balance_effects.csv")
# d: out-of-Location prediction; compare two additions separately to a
# common baseline that already contains the moisture x P interaction from Fig.4.
# This avoids counting that known interaction as novel microbial information.
# Use training-only scaling, including the response components, in every fold.
# Equal plot-weight pooled RMSE; diamonds are descriptive, not inferential CIs.
rawvars<-c("AI","Longitude","Latitude","NPP","DOC","SWC","DIN","DIP",funcs,"B1raw","B2raw","logP")
fold<-function(loc){
  tr<-d[d$Location!=loc,,drop=FALSE];te<-d[d$Location==loc,,drop=FALSE];tr$Location<-droplevels(tr$Location)
  for(k in rawvars){mu<-mean(tr[[k]]);s<-sd(tr[[k]]);if(!is.finite(s)||s==0)stop("Zero training variance: ",k);tr[[paste0("Z_",k)]]<-(tr[[k]]-mu)/s;te[[paste0("Z_",k)]]<-(te[[k]]-mu)/s}
  prepare<-function(a){a$Dryness<--a$Z_AI;a$Lon<-a$Z_Longitude;a$Lat<-a$Z_Latitude;a$B1<-a$Z_B1raw;a$B2<-a$Z_B2raw;a$ZlogP<-a$Z_logP;a$BG_EMF<-rowMeans(a[,paste0("Z_",funcs)]);a}
  tr<-prepare(tr);te<-prepare(te)
  base<-"BG_EMF ~ Dryness + Z_SWC * Z_DIP + Z_DIN + Z_NPP + Z_DOC"
  fs<-c(Base=paste0(base,space),YAS=paste0(base," + B1 + B2",space),Pcycle=paste0(base," + ZlogP",space))
  mods<-lapply(fs,fit,dat=tr)
  ee<-lapply(mods,function(m)te$BG_EMF-predict(m,newdata=te,re.form=NA,allow.new.levels=TRUE))
  data.frame(Location=as.character(loc),Plot=te$Plot,e0=ee$Base,eYAS=ee$YAS,eP=ee$Pcycle)
}
folds<-lapply(levels(d$Location),function(l)tryCatch(fold(l),error=function(e){warning("CV fold ",l,": ",conditionMessage(e));NULL}))
cv<-do.call(rbind,folds)
if(is.null(cv))cv<-data.frame(Location=character(),Plot=character(),e0=numeric(),eYAS=numeric(),eP=numeric())
fullcv<-nrow(cv)==nrow(d)&&length(unique(cv$Location))==nlevels(d$Location)
rmse<-function(x)sqrt(mean(x^2))
gains<-function(x) c(YAS=rmse(x$e0)-rmse(x$eYAS),Pcycle=rmse(x$e0)-rmse(x$eP))
loccv<-if(nrow(cv))do.call(rbind,lapply(split(cv,cv$Location),function(a){g<-gains(a);data.frame(Location=a$Location[1],module=names(g),gain=unname(g))}))else data.frame(Location=character(),module=character(),gain=numeric())
overall<-if(fullcv)gains(cv)else c(YAS=NA_real_,Pcycle=NA_real_)
write_out(cv,"d_LOLO_predictions.csv");write_out(loccv,"d_LOLO_by_location.csv")
write_out(data.frame(module=names(overall),gain=unname(overall),all_locations=fullcv),"d_LOLO_pooled.csv")
# 3. Editorial graphics: fixed physical coordinates; no patchwork or repeated pages.
# Color system matches Figure 2. Smaller text/axes, shallow strips, no box/grid.
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {
  warning("Times New Roman not found; using Liberation Serif if available, otherwise serif.")
  FONT<-if(any(systemfonts::system_fonts()$family=="Liberation Serif"))"Liberation Serif" else "serif"
}
TEAL<-"#20868A"; GOLD<-"#C18A43"; BLUE<-"#4077A4"; INK<-"#344C5D"; AX<-"#202020"; ZERO<-"#9B9B9B"
FS<-list(tag=12.5,header=9.6,axis=9.1,tick=8.5,stat=7.6,legend=8.0)
LW<-list(axis=1.05,tick=0.90,fit=2.0,zero=.8,ci=1.35)
U<-function(x)grid::unit(x,"inches"); N<-function(x)grid::unit(x,"native")
txt<-function(s,x,y,size=FS$tick,col=AX,face="plain",just="centre",rot=0)grid::grid.text(s,x=U(x),y=U(y),just=just,rot=rot,gp=grid::gpar(fontfamily=FONT,fontsize=size,col=col,fontface=face))
seg<-function(x1,y1,x2,y2,col=AX,lwd=LW$axis,lty=1)grid::grid.segments(U(x1),U(y1),U(x2),U(y2),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="butt"))
fmt<-function(x)format(x,trim=TRUE,scientific=FALSE,digits=4)
pfmt<-function(p)if(!is.finite(p))"P = NA" else if(p<.001)"P < 0.001" else sprintf("P = %.3f",p)
rng<-function(x,n=4,zero=FALSE){x<-x[is.finite(x)];if(zero)x<-c(x,0);t<-pretty(range(x),n=n);r<-range(t);list(lim=r+c(-1,1)*diff(r)*.035,ticks=t)}
ln<-function(x,y,col,lty=1,lwd=LW$fit)grid::grid.lines(N(x),N(y),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="round",linejoin="round"))
shade<-function(x,lo,hi,col,alpha=.13)grid::grid.polygon(N(c(x,rev(x))),N(c(lo,rev(hi))),gp=grid::gpar(fill=grDevices::adjustcolor(col,alpha.f=alpha),col=NA))
dots<-function(x,y,col,sz=1.35,filled=TRUE)grid::grid.points(N(x),N(y),pch=21,size=grid::unit(sz,"mm"),gp=grid::gpar(fill=if(filled)grDevices::adjustcolor(col,alpha.f=.82)else "white",col=if(filled)"white"else col,lwd=if(filled).4 else 1.1))
errh<-function(lo,hi,y,col)grid::grid.segments(N(lo),N(y),N(hi),N(y),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
errv<-function(x,lo,hi,col)grid::grid.segments(N(x),N(lo),N(x),N(hi),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
# Exactly four equal-size panels; independent x axes and full room for labels.
XL<-c(.81,3.82); YB<-c(3.04,.64); PW<-2.19; PH<-1.46
headers<-c("Strategy-specific responses","Phosphorus-cycling potential","Functional associations","Predictive contribution")
open<-function(i,xlim,ylim,xt,yt,xlab,ylab="",stat="",xl=fmt(xt),yl=fmt(yt)){
  j<-(i-1)%%2+1;k<-(i-1)%/%2+1;x0<-XL[j];y0<-YB[k];hy<-y0+PH+.36
  grid::grid.rect(x=U(x0),y=U(hy),width=U(PW),height=U(.18),just=c("left","centre"),gp=grid::gpar(fill="#E9EEF3",col=NA))
  txt(letters[i],x0-.20,hy,FS$tag,face="bold");txt(headers[i],x0+PW/2,hy,FS$header,face="bold")
  if(nzchar(stat))txt(stat,x0+.01,y0+PH+.145,FS$stat,just=c("left","centre"))
  if(nzchar(ylab))txt(ylab,x0-.57,y0+PH/2,FS$axis,rot=90)
  for(k in seq_along(xt)){p<-x0+PW*(xt[k]-xlim[1])/diff(xlim);seg(p,y0,p,y0-.037,lwd=LW$tick);txt(xl[k],p,y0-.105)}
  for(k in seq_along(yt)){p<-y0+PH*(yt[k]-ylim[1])/diff(ylim);seg(x0-.036,p,x0,p,lwd=LW$tick);txt(yl[k],x0-.065,p,just=c("right","centre"))}
  txt(xlab,x0+PW/2,y0-.265,FS$axis,face="plain")
  grid::pushViewport(grid::viewport(x=U(x0),y=U(y0),width=U(PW),height=U(PH),just=c("left","bottom"),xscale=xlim,yscale=ylim,clip="on"));list(x=x0,y=y0)
}
close<-function(p){grid::popViewport();seg(p$x,p$y,p$x+PW,p$y);seg(p$x,p$y,p$x,p$y+PH)}

# Compact, aligned layout; real estimates only. No sample-size annotations.
# a: three TPM responses; c: balance colors consistent with shared legend.
COLA<-c(Y=TEAL,A=GOLD,S=BLUE); COLB<-c(B1=BLUE,B2=GOLD)
A<-rng(c(sa$lo,sa$hi),4,TRUE);B<-rng(c(pb$lo,pb$hi),4,TRUE);WX<-rng(d$Z_SWC,4)
C<-rng(c(sc$lo,sc$hi),4,TRUE);D<-rng(c(loccv$gain,overall,0,-.01,.01),4,TRUE)
render<-function(){
 grid::grid.newpage()
 p<-open(1,A$lim,c(.45,3.55),A$ticks,3:1,"Dryness coefficient (\u03B2)","","Log TPM, standardized",yl=c("Y","A","S"))
 ln(c(0,0),c(.45,3.55),ZERO,2,LW$zero)
 for(i in seq_len(nrow(sa))){s<-sa[i,];col<-COLA[[s$variable]];yy<-4-match(s$variable,abc);errh(s$lo,s$hi,yy,col);dots(s$beta,yy,col,1.7,filled=s$q<.05)}
 close(p)
 p<-open(2,WX$lim,B$lim,WX$ticks,B$ticks,"SWC (standardized)","DIP\u2013P cycling slope (\u03B2)",paste0("SWC \u00D7 DIP: ",pfmt(sb$p)))
 ln(WX$lim,c(0,0),ZERO,2,LW$zero);shade(pb$x,pb$lo,pb$hi,TEAL,.15);ln(pb$x,pb$fit,TEAL,if(sb$p<.05)1 else 2);close(p)
 p<-open(3,C$lim,c(.45,4.55),C$ticks,4:1,"Standardized coefficient (\u03B2)","","Joint balance model",yl=funcs)
 ln(c(0,0),c(.45,4.55),ZERO,2,LW$zero)
 for(i in seq_len(nrow(sc))){s<-sc[i,];yy<-5-match(s$function_name,funcs)+if(s$variable=="B1").13 else -.13;col<-COLB[[s$variable]];errh(s$lo,s$hi,yy,col);dots(s$beta,yy,col,1.4,filled=s$q<.05)}
 close(p)
 p<-open(4,D$lim,c(.4,2.6),D$ticks,c(2,1),"RMSE reduction","",if(fullcv)"Held-out Location validation" else "Incomplete CV; pooled omitted",yl=c("YAS","P cycling"))
 ln(c(0,0),c(.4,2.6),ZERO,2,LW$zero)
 for(k in c("YAS","Pcycle")){
  a<-loccv[loccv$module==k,,drop=FALSE]; yy<-if(k=="YAS")2 else 1;col<-if(k=="YAS")INK else TEAL
  if(nrow(a))dots(a$gain,yy+.13+seq(-.12,.12,length.out=nrow(a)),col,1.15)
  if(fullcv)grid::grid.points(N(overall[[k]]),N(yy-.20),pch=23,size=grid::unit(2.0,"mm"),gp=grid::gpar(fill=col,col="white",lwd=.6))
 }
 close(p)
 # Legend is only for the two balances in c; a labels the gene sets directly.
 y<-.13;seg(.75,y,.95,y,COLB[['B1']],LW$fit);txt("B1: (S,A) vs Y",1.00,y,FS$legend,just=c("left","centre"));seg(2.70,y,2.90,y,COLB[['B2']],LW$fit);txt("B2: S vs A",2.95,y,FS$legend,just=c("left","centre"));
 grid::grid.points(U(4.54),U(y),pch=23,size=grid::unit(1.7,"mm"),gp=grid::gpar(fill=INK,col=INK));txt("Pooled CV",4.66,y,FS$legend,just=c("left","centre"))
 invisible(NULL)
}
export<-function(opener){opener();id<-grDevices::dev.cur();on.exit(grDevices::dev.off(id),add=TRUE);render()}
stem<-file.path(OUT,"Figure5_Nature_H3_Revised")
export(function()ragg::agg_png(paste0(stem,"_preview.png"),width=WIDTH,height=HEIGHT,units="in",res=300,background="white"))
export(function()ragg::agg_tiff(paste0(stem,"_1200dpi.tiff"),width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white"))
if(capabilities("cairo"))tryCatch(export(function()grDevices::cairo_pdf(paste0(stem,".pdf"),width=WIDTH,height=HEIGHT,family=FONT,bg="white")),error=function(e)warning("PDF export failed: ",conditionMessage(e))) else warning("Cairo unavailable; TIFF and PNG saved.")
cat("\nFigure 5 saved: ",normalizePath(OUT),"\n",sep="")
if(interactive() && .Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(paste0(stem,"_preview.png"))),error=function(e)NULL)
# Supplementary diagnostics after successful graphic export.
# No additional plots or new pages in the main PDF.
tryCatch({
  # Original ratios and direct P-cycle response retained for comparison.
  sr<-do.call(rbind,lapply(c("SY","AY","B1","B2","ZlogP"),function(k)cbind(variable=k,coefrow(fit(paste0(k," ~ Dryness",space),d),"Dryness",k))))
  sr$q<-p.adjust(sr$p,"BH");write_out(sr,"Supplement_original_ratios_and_balances.csv")
  write_out(cbind(variable=rownames(cor(d[,c("SY","AY","B1","B2","ZlogP")])),as.data.frame(cor(d[,c("SY","AY","B1","B2","ZlogP")]))),"Supplement_strategy_correlations.csv")
  # Fixed-effect design VIF, not a random-effect diagnostic.
  vv<-c("B1","B2","Dryness","Z_SWC","Z_DIN","Z_DIP","Lon","Lat")
  vf<-sapply(vv,function(k){r2<-summary(lm(reformulate(setdiff(vv,k),response=k),data=d))$r.squared;1/(1-r2)})
  write_out(data.frame(variable=names(vf),VIF=unname(vf)),"Supplement_VIF.csv")
  ma<-fit(paste0("AY ~ Z_SWC * Z_DIP + Z_DIN + Dryness",space),d)
  sba<-coefrow(ma,"Z_SWC:Z_DIP","general_acquisition_interaction")
  write_out(rbind(sb,sba),"Supplement_Pcycle_vs_general_acquisition.csv")
  # Leave-one-location-out robustness of the primary P-cycle interaction.
  loo<-do.call(rbind,lapply(levels(d$Location),function(l)tryCatch({dd<-droplevels(d[d$Location!=l,]);m<-fit(paste0("ZlogP ~ Z_SWC * Z_DIP + Z_DIN + Dryness",space),dd);cbind(excluded=l,coefrow(m,"Z_SWC:Z_DIP","Pcycle_LOLO"))},error=function(e){warning("LOLO interaction ",l,": ",conditionMessage(e));NULL})))
  if(!is.null(loo))write_out(loo,"Supplement_Pcycle_LOLO_interaction.csv")
},error=function(e)warning("Supplement skipped: ",conditionMessage(e)))
writeLines(c("a: separate log TPM slopes; TPM is relative abundance, not absolute abundance or expression. BH correction across three slopes.","b: P_cycling is a broad P-cycle gene-potential proxy, not actual P acquisition rate; line type refers to interaction P.","c: B1 = sqrt(2/3)*log(sqrt(S*A)/Y); B2 = log(S/A)/sqrt(2). Both standardized and fitted jointly, BH across eight coefficients; filled dots q < 0.05. ILR basis orthogonality does not guarantee empirical independence. VIF and correlations in supplementary tables.","d: held-out Location errors, resource baseline includes SWC*DIP; YAS balances and P cycling added separately. Positive gain means improvement; diamonds are pooled RMSE differences, not confidence intervals. Training-fold scaling avoids leakage. Do not compare this directly with the previous baseline without the interaction.","All fixed effects include spatial covariates and Location random intercept; ML and nominal Wald intervals, singular fits flagged. Only ten Locations warrant caution. Observational association, not causal mediation.",paste("Plots:",nrow(d),"Locations:",nlevels(d$Location)),paste("Font:",FONT)),file.path(OUT,"Figure5_notes.txt"),useBytes=TRUE)
message("Figure 5 revised complete.")
})

})

# ==================== Figure6 ====================
run_figure("Figure6", {
# Figure 6 | Comparative evidence for three resource-constraint hypotheses
# Exact workbook-specific edition; 2026-12-05. No sheet/column menus.
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
YAS_NAME <- basename(YAS_DATA_FILE)
YAS_FILE <- YAS_DATA_FILE # optional full path; if not found, select this exact workbook
YAS_SHEET <- "YAS_Necromass_74sites"
YAS_ID <- "Plot"
YAS_COL <- c(Y="Y_TPM_sum", A="A_TPM_sum", S="S_TPM_sum")
set.seed(20261205)
message("Figure 6 | Three competing hypotheses | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else file.choose()
}
if(!file.exists(DATA_FILE)) stop("Workbook not found.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure6_Comparison_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,TN=64L,TP=66L,DIP=69L,POC=71L,MAOC=72L,DOC=73L,NO2=76L,MBC=79L,NO3=80L,NH4=81L,MBP=82L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u5168\u6C2E%","\u5168\u78F7\u542B\u91CFg/kg","\u6EB6\u89E3\u6027\u65E0\u673A\u78F7\u542B\u91CFmg/kg","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u6837\u54C1\u4E2DDOC\u542B\u91CF(mg/kg)","\u4E9A\u785D\u6C2E\u542B\u91CFmg/kg","MBC\u542B\u91CF(mg/kg)","\u785D\u6001\u6C2E\u542B\u91CFmg/kg","\u94F5\u6001\u6C2E\u542B\u91CFmg/kg","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- measures
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,setdiff(measures,c("Longitude","Latitude"))])<0))stop("Unexpected negative measurements.")
# Exact plot-level YAS workbook; do not choose a sheet from the plant-soil table.
if(!nzchar(YAS_FILE)){
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desks <- unique(c(dirname(DATA_FILE),file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desks,YAS_NAME)
  hit <- candidates[file.exists(candidates)]
  YAS_FILE <- if(length(hit)) hit[1] else {message("Select: ",YAS_NAME);file.choose()}
}
if(!file.exists(YAS_FILE))stop("YAS workbook not found.")
if(identical(normalizePath(YAS_FILE),normalizePath(DATA_FILE)))stop("Select the separate 74-site YAS workbook, not the plant-soil workbook.")
if(!YAS_SHEET %in% readxl::excel_sheets(YAS_FILE))stop("Incorrect YAS workbook: required sheet YAS_Necromass_74sites is absent. Select the uploaded (2).xlsx file.")
yas <- as.data.frame(readxl::read_excel(YAS_FILE,sheet=YAS_SHEET,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
needed <- c(YAS_ID,unname(YAS_COL),"P_cycling")
if(!all(needed %in% names(yas)))stop("YAS columns missing: ",paste(setdiff(needed,names(yas)),collapse=", "))
key <- function(x)toupper(trimws(as.character(x)))
y <- data.frame(ID=key(yas[[YAS_ID]]),Y=num(yas[[YAS_COL[["Y"]]]],"Y"),A=num(yas[[YAS_COL[["A"]]]],"A"),S=num(yas[[YAS_COL[["S"]]]],"S"),Pcycle=num(yas[["P_cycling"]],"P_cycling"),stringsAsFactors=FALSE)
y <- y[!is.na(y$ID)&nzchar(y$ID),,drop=FALSE]
message("YAS workbook: ",basename(YAS_FILE)," | sheet: ",YAS_SHEET," | unique rows: ",nrow(y))
if(anyDuplicated(y$ID))stop("Duplicate YAS plot IDs: resolve sequencing repeats before analysis; no automatic aggregation.")
if(anyDuplicated(key(d$Plot)))stop("Number Plot is not unique across Locations; use a verified matching key.")
if(any(as.matrix(y[,c("Y","A","S")])<0,na.rm=TRUE))stop("Negative TPM values.")
m<-match(key(d$Plot),y$ID); d$Y<-y$Y[m];d$A<-y$A[m];d$S<-y$S[m];d$Pcycle<-y$Pcycle[m]
valid<-complete.cases(d[,c("Y","A","S","Pcycle")]) & d$Y>0 & d$A>0 & d$S>0 & d$Pcycle>0
utils::write.csv(d[!valid,c("Location","Plot","Y","A","S","Pcycle")],file.path(OUT,"YAS_unmatched_or_nonpositive.csv"),row.names=FALSE)
d<-d[valid,,drop=FALSE]
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient matched positive YAS plots. Check IDs, TPM and sample matching.")
d$Location<-factor(d$Location)
d$DIN<-d$NO2+d$NO3+d$NH4
z<-function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness<-z(-d$AI);d$Lon<-z(d$Longitude);d$Lat<-z(d$Latitude)
for(k in c("SWC","DIN","DIP","NPP","DOC","POC","MAOC","MBC","MBP"))d[[paste0("Z_",k)]]<-z(d[[k]])

# Same common sample for all main panels. Log TPM is relative gene abundance,
# not absolute abundance, measured allocation, or realized physiological rates.
d$logY<-log(d$Y); d$logA<-log(d$A); d$logS<-log(d$S); d$logP<-log(d$Pcycle)
for(k in c("Y","A","S","P")) d[[paste0("Zlog",k)]]<-z(d[[paste0("log",k)]])
# Orthonormal log-ratio basis for the three positive YAS TPM components.
# B1 > 0: S and A jointly enriched relative to Y.
# B2 > 0: S enriched relative to A. Orthogonal basis does NOT guarantee
# empirical uncorrelatedness. Both are included jointly and checked for VIF.
d$B1raw<-sqrt(2/3)*((d$logS+d$logA)/2-d$logY)
d$B2raw<-(d$logS-d$logA)/sqrt(2)
d$B1<-z(d$B1raw); d$B2<-z(d$B2raw)
d$SY<-z(d$logS-d$logY); d$AY<-z(d$logA-d$logY)
funcs<-c("POC","MAOC","MBC","MBP")
d$BG_EMF<-rowMeans(d[,paste0("Z_",funcs)])
write_out<-function(x,name)utils::write.csv(x,file.path(OUT,name),row.names=FALSE,fileEncoding="UTF-8")
write_out(d,"Figure6_matched_plots.csv")
cat("Matched plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"


# 3. All eight combinations, same response, rows and spatial controls.
# H1 and H3 are proxy modules, not measured causal mechanisms. H2 includes
# the moisture x P interaction motivated by Fig. 4, so this is a follow-up
# comparison, not independent confirmation on new observations.
modules <- list(H1=c("Z_NPP","Z_DOC"),
                H2=c("Z_SWC","Z_DIN","Z_DIP","Z_SWC:Z_DIP"),
                H3=c("B1","B2","ZlogP"))
sets <- list(Base=character(0), H1="H1", H2="H2", H3="H3",
             H12=c("H1","H2"), H13=c("H1","H3"),
             H23=c("H2","H3"), Full=c("H1","H2","H3"))
forms <- vapply(sets,function(k)paste0("BG_EMF ~ ",paste(c("Dryness",unlist(modules[k],use.names=FALSE)),collapse=" + "),space),character(1))
# Avoid anova.merMod calls on different data expressions. No likelihood
# comparisons are required for the figure. Keep covariance estimates flagged.
mods <- lapply(forms,fit,dat=d)
if(any(vapply(mods,nobs,numeric(1))!=nrow(d)))stop("Models do not have identical samples.")
model_tab <- do.call(rbind,lapply(names(mods),function(k){m<-mods[[k]];ll<-logLik(m);np<-attr(ll,"df");nn<-nobs(m);aa<-AIC(m);data.frame(model=k,n=nn,k=np,AIC=aa,AICc=if(nn>np+1)aa+2*np*(np+1)/(nn-np-1)else NA_real_,singular=lme4::isSingular(m))}))
write_out(model_tab,"Model_diagnostics.csv")

# a. Conditional GLS commonality: hold the residual covariance fixed at the
# full mixed-model estimate for all 2^3 combinations. R(S) is the fraction
# of BASELINE weighted residual SS removed by adding S. This is NOT the
# usual marginal/conditional mixed-model R2. Shared fractions may be negative
# (suppression); do not truncate or interpret as causal contributions.
commonality <- function(dat,model_full){
  vloc<-as.numeric(lme4::VarCorr(model_full)$Location[1,1]); ve<-sigma(model_full)^2
  if(!is.finite(ve)||ve<=0||!is.finite(vloc)||vloc<0)stop("Invalid covariance estimate")
  V<-diag(ve,nrow(dat))+vloc*outer(as.character(dat$Location),as.character(dat$Location),FUN="==")
  L<-t(chol(V)); yw<-forwardsolve(L,dat$BG_EMF)
  sse<-vapply(forms,function(f){mm<-model.matrix(lme4::nobars(as.formula(f)),dat);xw<-forwardsolve(L,mm);m<-lm.fit(xw,yw);if(m$rank<ncol(mm))stop("Rank-deficient GLS design");sum(m$residuals^2)},numeric(1))
  if(sse["Base"]<=0)stop("Invalid baseline residual SS")
  rr<-1-sse/sse["Base"]
  u1<-rr[["Full"]]-rr[["H23"]];u2<-rr[["Full"]]-rr[["H13"]];u3<-rr[["Full"]]-rr[["H12"]]
  shared12<-rr[["H13"]]+rr[["H23"]]-rr[["H3"]]-rr[["Full"]]
  shared13<-rr[["H12"]]+rr[["H23"]]-rr[["H2"]]-rr[["Full"]]
  shared23<-rr[["H12"]]+rr[["H13"]]-rr[["H1"]]-rr[["Full"]]
  shared123<-rr[["H1"]]+rr[["H2"]]+rr[["H3"]]-rr[["H12"]]-rr[["H13"]]-rr[["H23"]]+rr[["Full"]]
  parts<-c(H1=u1,H2=u2,H3=u3,H12=shared12,H13=shared13,H23=shared23,H123=shared123)
  stopifnot(abs(sum(parts)-rr[["Full"]])<1e-7)
  list(r=rr,parts=parts,main=c(H1=u1,H2=u2,H3=u3,Shared=sum(parts[4:7])),full=rr[["Full"]])
}
ca <- commonality(d,mods$Full)
write_out(data.frame(module=names(ca$parts),fraction=unname(ca$parts)),"a_commonality_all_fractions.csv")
write_out(data.frame(model=names(ca$r),conditional_R2=unname(ca$r)),"a_common_covariance_R2.csv")

# b. Dryness coefficient in baseline, each module separately, and all modules.
# These are conditional associations, not mediated/causal fractions.
main_names <- c("Base","H1","H2","H3","Full")
sb <- do.call(rbind,lapply(main_names,function(k)coefrow(mods[[k]],"Dryness",k)))
write_out(sb,"b_dryness_coefficients.csv")

# c. Is the moisture-dependent P association retained when competing modules
# are included? Both curves are for BG-EMF (NOT the total EMF in Fig. 4).
# Pointwise fixed-effect Wald 95% CI; conditional slope of Z_DIP at each SWC.
xc <- seq(min(d$Z_SWC),max(d$Z_SWC),length.out=180)
nd <- data.frame(Z_SWC=xc,Z_DIP=0,Z_DIN=0,Dryness=0,Lon=0,Lat=0,Z_NPP=0,Z_DOC=0,B1=0,B2=0,ZlogP=0)
nd1 <- nd; nd1$Z_DIP <- 1
pc <- setNames(lapply(c("H2","Full"),function(k)cbind(x=xc,contrast(mods[[k]],X(mods[[k]],nd1)-X(mods[[k]],nd)))),c("H2","Full"))
sc <- do.call(rbind,lapply(c("H2","Full"),function(k)coefrow(mods[[k]],"Z_SWC:Z_DIP",k)))
write_out(sc,"c_P_moisture_interactions.csv")
write_out(do.call(rbind,lapply(names(pc),function(k)cbind(model=k,pc[[k]]))),"c_conditional_DIP_slopes.csv")

# d. Leave-one-Location-out (LOLO) validation. All eight models are refit
# per fold, using training-only standardization including the response.
# New Location random effects set to zero (population prediction).
# Primary plot: gain vs the identical baseline; also report drop-one gains
# from full model. If any fold fails, no pooled gain is reported for any model.
rawvars <- c("AI","Longitude","Latitude","NPP","DOC","SWC","DIN","DIP",funcs,"B1raw","B2raw","logP")
fold <- function(loc){
  tr<-droplevels(d[d$Location!=loc,,drop=FALSE]);te<-d[d$Location==loc,,drop=FALSE]
  for(k in rawvars){mu<-mean(tr[[k]]);s<-sd(tr[[k]]);if(!is.finite(s)||s<=0)stop("Zero training variance: ",k);tr[[paste0("Z_",k)]]<-(tr[[k]]-mu)/s;te[[paste0("Z_",k)]]<-(te[[k]]-mu)/s}
  prep<-function(a){a$Dryness<--a$Z_AI;a$Lon<-a$Z_Longitude;a$Lat<-a$Z_Latitude;a$B1<-a$Z_B1raw;a$B2<-a$Z_B2raw;a$ZlogP<-a$Z_logP;a$BG_EMF<-rowMeans(a[,paste0("Z_",funcs)]);a}
  tr<-prep(tr);te<-prep(te)
  mm<-lapply(forms,fit,dat=tr)
  out<-data.frame(Location=as.character(loc),Plot=te$Plot,observed=te$BG_EMF)
  for(k in names(mm))out[[k]]<-te$BG_EMF-predict(mm[[k]],newdata=te,re.form=NA,allow.new.levels=TRUE)
  out
}
folds<-lapply(levels(d$Location),function(l)tryCatch(fold(l),error=function(e){warning("CV fold ",l,": ",conditionMessage(e));NULL}))
cv<-do.call(rbind,folds)
if(is.null(cv))cv<-data.frame(Location=character(),Plot=character())
fullcv<-nrow(cv)==nrow(d)&&length(unique(cv$Location))==nlevels(d$Location)
rmse<-function(x)sqrt(mean(x^2))
shown<-c("H1","H2","H3","Full")
gains<-function(a){e<-rmse(a$Base);setNames(vapply(shown,function(k)e-rmse(a[[k]]),numeric(1)),shown)}
loccv<-if(nrow(cv))do.call(rbind,lapply(split(cv,cv$Location),function(a){g<-gains(a);data.frame(Location=a$Location[1],module=names(g),gain=unname(g))}))else data.frame(Location=character(),module=character(),gain=numeric())
overall<-if(fullcv)gains(cv)else setNames(rep(NA_real_,length(shown)),shown)
write_out(cv,"d_LOLO_predictions.csv");write_out(loccv,"d_LOLO_by_location.csv")
write_out(data.frame(module=names(overall),gain=unname(overall),all_locations=fullcv),"d_LOLO_pooled.csv")
if(fullcv){drop<-c(H1=rmse(cv$H23)-rmse(cv$Full),H2=rmse(cv$H13)-rmse(cv$Full),H3=rmse(cv$H12)-rmse(cv$Full));write_out(data.frame(module=names(drop),unique_CV_gain=unname(drop)),"d_LOLO_drop_one_module.csv")}
# 3. Editorial graphics: fixed physical coordinates; no patchwork or repeated pages.
# Color system matches Figure 2. Smaller text/axes, shallow strips, no box/grid.
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {
  warning("Times New Roman not found; using Liberation Serif if available, otherwise serif.")
  FONT<-if(any(systemfonts::system_fonts()$family=="Liberation Serif"))"Liberation Serif" else "serif"
}
TEAL<-"#20868A"; GOLD<-"#C18A43"; BLUE<-"#4077A4"; INK<-"#344C5D"; AX<-"#202020"; ZERO<-"#9B9B9B"
FS<-list(tag=12.5,header=9.0,axis=9.1,tick=8.5,stat=7.6,legend=8.0)
LW<-list(axis=1.05,tick=0.90,fit=2.0,zero=.8,ci=1.35)
U<-function(x)grid::unit(x,"inches"); N<-function(x)grid::unit(x,"native")
txt<-function(s,x,y,size=FS$tick,col=AX,face="plain",just="centre",rot=0)grid::grid.text(s,x=U(x),y=U(y),just=just,rot=rot,gp=grid::gpar(fontfamily=FONT,fontsize=size,col=col,fontface=face))
seg<-function(x1,y1,x2,y2,col=AX,lwd=LW$axis,lty=1)grid::grid.segments(U(x1),U(y1),U(x2),U(y2),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="butt"))
fmt<-function(x)format(x,trim=TRUE,scientific=FALSE,digits=4)
pfmt<-function(p)if(!is.finite(p))"P = NA" else if(p<.001)"P < 0.001" else sprintf("P = %.3f",p)
rng<-function(x,n=4,zero=FALSE){x<-x[is.finite(x)];if(zero)x<-c(x,0);t<-pretty(range(x),n=n);r<-range(t);list(lim=r+c(-1,1)*diff(r)*.035,ticks=t)}
ln<-function(x,y,col,lty=1,lwd=LW$fit)grid::grid.lines(N(x),N(y),gp=grid::gpar(col=col,lwd=lwd,lty=lty,lineend="round",linejoin="round"))
shade<-function(x,lo,hi,col,alpha=.13)grid::grid.polygon(N(c(x,rev(x))),N(c(lo,rev(hi))),gp=grid::gpar(fill=grDevices::adjustcolor(col,alpha.f=alpha),col=NA))
dots<-function(x,y,col,sz=1.35,filled=TRUE)grid::grid.points(N(x),N(y),pch=21,size=grid::unit(sz,"mm"),gp=grid::gpar(fill=if(filled)grDevices::adjustcolor(col,alpha.f=.82)else "white",col=if(filled)"white"else col,lwd=if(filled).4 else 1.1))
errh<-function(lo,hi,y,col)grid::grid.segments(N(lo),N(y),N(hi),N(y),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
errv<-function(x,lo,hi,col)grid::grid.segments(N(x),N(lo),N(x),N(hi),gp=grid::gpar(col=col,lwd=LW$ci,lineend="round"))
# Exactly four equal-size panels; independent x axes and full room for labels.
XL<-c(.81,3.82); YB<-c(3.04,.64); PW<-2.19; PH<-1.46
headers<-c("Independent and shared effects","Dryness across hypotheses","Moisture-dependent P effect","Predictive contribution")
open<-function(i,xlim,ylim,xt,yt,xlab,ylab="",stat="",xl=fmt(xt),yl=fmt(yt)){
  j<-(i-1)%%2+1;k<-(i-1)%/%2+1;x0<-XL[j];y0<-YB[k];hy<-y0+PH+.36
  grid::grid.rect(x=U(x0),y=U(hy),width=U(PW),height=U(.18),just=c("left","centre"),gp=grid::gpar(fill="#E9EEF3",col=NA))
  txt(letters[i],x0-.20,hy,FS$tag,face="bold");txt(headers[i],x0+PW/2,hy,FS$header,face="bold")
  if(nzchar(stat))txt(stat,x0+.01,y0+PH+.145,FS$stat,just=c("left","centre"))
  if(nzchar(ylab))txt(ylab,x0-.57,y0+PH/2,FS$axis,rot=90)
  for(k in seq_along(xt)){p<-x0+PW*(xt[k]-xlim[1])/diff(xlim);seg(p,y0,p,y0-.037,lwd=LW$tick);txt(xl[k],p,y0-.105)}
  for(k in seq_along(yt)){p<-y0+PH*(yt[k]-ylim[1])/diff(ylim);seg(x0-.036,p,x0,p,lwd=LW$tick);txt(yl[k],x0-.065,p,just=c("right","centre"))}
  txt(xlab,x0+PW/2,y0-.265,FS$axis,face="plain")
  grid::pushViewport(grid::viewport(x=U(x0),y=U(y0),width=U(PW),height=U(PH),just=c("left","bottom"),xscale=xlim,yscale=ylim,clip="on"));list(x=x0,y=y0)
}
close<-function(p){grid::popViewport();seg(p$x,p$y,p$x+PW,p$y);seg(p$x,p$y,p$x,p$y+PH)}


# 4. Draw compact, real-data-only panels. The module names are repeated in
# panels a,b,d; use consistent colors throughout the figure.
COL<-c(Base=INK,H1=TEAL,H2=GOLD,H3=BLUE,Full="#384958",Shared="#9B9B9B")
labelsA<-c("H1","H2","H3","Shared")
A<-rng(c(ca$main,0),4,TRUE);B<-rng(c(sb$lo,sb$hi,0),4,TRUE)
C<-rng(unlist(lapply(pc,function(q)c(q$lo,q$hi,0))),4,TRUE);WX<-rng(d$Z_SWC,4)
D<-rng(c(loccv$gain,overall,0,-.01,.01),4,TRUE)
render<-function(){
 grid::grid.newpage()
 p<-open(1,A$lim,c(.45,4.55),A$ticks,4:1,"Unique / shared fraction","",sprintf("Combined fraction: %.1f%%",100*ca$full),xl=paste0(round(100*A$ticks),"%"),yl=labelsA)
 ln(c(0,0),c(.45,4.55),ZERO,2,LW$zero)
 for(i in seq_along(labelsA)){k<-labelsA[i];v<-ca$main[[k]];yy<-5-i;if(v!=0)grid::grid.rect(x=N(v/2),y=N(yy),width=N(abs(v)),height=N(.43),gp=grid::gpar(fill=grDevices::adjustcolor(COL[[k]],alpha.f=.88),col=NA));dots(v,yy,COL[[k]],1.35)}
 close(p)
 p<-open(2,B$lim,c(.45,5.55),B$ticks,5:1,"Dryness coefficient (\u03B2)","","Same belowground response",yl=c("Base","+ H1","+ H2","+ H3","All"))
 ln(c(0,0),c(.45,5.55),ZERO,2,LW$zero)
 for(i in seq_len(nrow(sb))){s<-sb[i,];k<-as.character(s$model);yy<-6-match(k,main_names);errh(s$lo,s$hi,yy,COL[[k]]);dots(s$beta,yy,COL[[k]],1.55,filled=s$p<.05)}
 close(p)
 p<-open(3,WX$lim,C$lim,WX$ticks,C$ticks,"SWC (standardized)","DIP\u2013BG-EMF slope (\u03B2)",paste0("H2: ",pfmt(sc$p[1]),"; all: ",pfmt(sc$p[2])))
 ln(WX$lim,c(0,0),ZERO,2,LW$zero)
 for(k in c("H2","Full")){q<-pc[[k]];shade(q$x,q$lo,q$hi,COL[[k]],if(k=="H2").13 else .09)}
 for(k in c("H2","Full")){q<-pc[[k]];pv<-sc$p[match(k,sc$model)];ln(q$x,q$fit,COL[[k]],if(pv<.05)1 else 2)}
 close(p)
 p<-open(4,D$lim,c(.45,4.55),D$ticks,4:1,"RMSE reduction","",if(fullcv)"Held-out Location validation"else "Incomplete CV; pooled omitted",yl=c("H1","H2","H3","All"))
 ln(c(0,0),c(.45,4.55),ZERO,2,LW$zero)
 for(i in seq_along(shown)){k<-shown[i];a<-loccv[loccv$module==k,,drop=FALSE];yy<-5-i;col<-COL[[k]];if(nrow(a))dots(a$gain,yy+.09+seq(-.10,.10,length.out=nrow(a)),col,1.15);if(fullcv)grid::grid.points(N(overall[[k]]),N(yy-.22),pch=23,size=grid::unit(2,"mm"),gp=grid::gpar(fill=col,col="white",lwd=.6))}
 close(p)
 # Compact legend. H2 (gold) and full (ink) also label the curves in c.
 y<-.14
 for(i in 1:4){k<-c("H1","H2","H3","Full")[i];xx<-c(.48,1.68,2.89,4.10)[i];seg(xx,y,xx+.16,y,COL[[k]],LW$fit);txt(c("Carbon","Water\u2013nutrients","Microbial","All modules")[i],xx+.20,y,7.6,just=c("left","centre"))}
 grid::grid.points(U(5.33),U(y),pch=23,size=grid::unit(1.65,"mm"),gp=grid::gpar(fill=INK,col=INK));txt("Pooled CV",5.45,y,7.6,just=c("left","centre"))
 invisible(NULL)
}
export<-function(opener){opener();id<-grDevices::dev.cur();on.exit(grDevices::dev.off(id),add=TRUE);render()}
stem<-file.path(OUT,"Figure6_Nature_Comparative_Hypotheses")
export(function()ragg::agg_png(paste0(stem,"_preview.png"),width=WIDTH,height=HEIGHT,units="in",res=300,background="white"))
export(function()ragg::agg_tiff(paste0(stem,"_1200dpi.tiff"),width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white"))
if(capabilities("cairo"))tryCatch(export(function()grDevices::cairo_pdf(paste0(stem,".pdf"),width=WIDTH,height=HEIGHT,family=FONT,bg="white")),error=function(e)warning("PDF export failed: ",conditionMessage(e))) else warning("Cairo unavailable; TIFF and PNG saved.")
cat("\nFigure 6 saved: ",normalizePath(OUT),"\n",sep="")
if(interactive() && .Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(paste0(stem,"_preview.png"))),error=function(e)NULL)

# 5. Sensitivity checks AFTER successful figure export. Do not block the figure.
tryCatch({
  # VIF for every fixed term of the full model, including the interaction.
  mm<-model.matrix(lme4::nobars(as.formula(forms[["Full"]])),d);mm<-mm[,colnames(mm)!="(Intercept)",drop=FALSE]
  vf<-vapply(seq_len(ncol(mm)),function(i){fit0<-lm.fit(cbind(1,mm[,-i,drop=FALSE]),mm[,i]);s0<-sum((mm[,i]-mean(mm[,i]))^2);s0/sum(fit0$residuals^2)},numeric(1))
  write_out(data.frame(term=colnames(mm),VIF=vf),"Supplement_full_model_VIF.csv")
  # Leave one Location out, fixed original scaling: sensitivity of commonality
  # and interaction coefficients to influential clusters, not predictive CV.
  loo<-lapply(levels(d$Location),function(l)tryCatch({dd<-droplevels(d[d$Location!=l,,drop=FALSE]);m<-fit(forms[["Full"]],dd);aa<-commonality(dd,m);bb<-coefrow(m,"Z_SWC:Z_DIP","Full");data.frame(excluded=l,H1=aa$main[["H1"]],H2=aa$main[["H2"]],H3=aa$main[["H3"]],shared=aa$main[["Shared"]],full=aa$full,P_interaction=bb$beta,p=bb$p,singular=bb$singular)},error=function(e){warning("Sensitivity fold ",l,": ",conditionMessage(e));NULL}))
  tab<-do.call(rbind,loo);if(!is.null(tab))write_out(tab,"Supplement_LOLO_sensitivity.csv")
  # Paired cluster bootstrap, retaining full-model covariance estimation within
  # each replicate. Resample entire Locations with replacement; renamed groups
  # are independent bootstrap clusters. Small cluster count limits inference.
  NBOOT<-399L;locs<-levels(d$Location)
  boot<-lapply(seq_len(NBOOT),function(i)tryCatch({pick<-sample(locs,length(locs),replace=TRUE);dd<-do.call(rbind,lapply(seq_along(pick),function(j){a<-d[d$Location==pick[j],,drop=FALSE];a$Location<-paste0("boot",j);a}));dd$Location<-factor(dd$Location);m<-fit(forms[["Full"]],dd);aa<-commonality(dd,m);c(aa$main,Total=aa$full,H2_minus_H1=aa$main[["H2"]]-aa$main[["H1"]],H2_minus_H3=aa$main[["H2"]]-aa$main[["H3"]],P_interaction=unname(lme4::fixef(m)["Z_SWC:Z_DIP"]))},error=function(e)NULL))
  good<-Filter(Negate(is.null),boot);if(length(good)>=.8*NBOOT){bt<-do.call(rbind,good);qq<-apply(bt,2,quantile,c(.025,.975),na.rm=TRUE);write_out(data.frame(term=colnames(bt),lo=qq[1,],hi=qq[2,],successful=length(good),requested=NBOOT),"Supplement_cluster_bootstrap_CI.csv")}else warning("Too few valid bootstrap replicates; intervals omitted: ",length(good),"/",NBOOT)
},error=function(e)warning("Supplement skipped: ",conditionMessage(e)))
writeLines(c("All models use common plots, a four-indicator belowground EMF (NPP excluded), longitude, latitude, Dryness and Location random intercept.","H1 = NPP + DOC; H2 = SWC + DIN + DIP + SWC:DIP; H3 = two YAS ILR balances + log P_cycling TPM. These are proxies, not causal pathways.","a: conditional GLS commonality using a fixed full-model covariance; fractions of baseline weighted residual SS removed. Shared is net of all pair/triple overlaps and may be negative. Not mixed-model marginal R2. Unique fractions are descriptive; bootstrap contrasts in supplement.","b: fixed-effect coefficients and pointwise nominal Wald 95% CIs. Changes are not mediated percentages.","c: H2-only (gold) versus all modules (dark), slope of DIP conditional on moisture; linestyle refers to interaction P. BG-EMF differs from total EMF in Figure 4; no independent data validation.","d: positive RMSE gain is better prediction than baseline. Pooled diamonds are descriptive; all folds must succeed. Fold-specific training scaling and population-level predictions. Drop-one module gains in supplementary CSV.","Singular fits are retained and flagged; collinearity and few independent Locations limit inference. TPM is relative gene-set potential, not realized rates.",paste("Plots:",nrow(d),"Locations:",nlevels(d$Location)),paste("Font:",FONT)),file.path(OUT,"Figure6_notes.txt"),useBytes=TRUE)
message("Figure 6 complete.")
})

})

# ==================== FigureS1 ====================
run_figure("FigureS1", {
# Figure S1 | Spatial distribution and environmental characteristics
# FINAL V9 - one Dryness definition and one colour scale for a/b/c.
# Same full-sample z(-AI); panel b excludes extreme AI only for display.
# Full colour range with non-uniform colour stops to preserve contrast.
# Statistical analyses and working V7 input/device routines retained.
# Windows R GUI, UTF-8. Run the whole file with source(file.choose(), encoding="UTF-8")
# No NPP screening. Exact headers from 2026 workbook. Map uses YOUR Xinjiang SHP.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional: full path to original Excel workbook
SHP_FILE <- MAP_SHAPEFILE # optional exact .shp path; blank opens direct SHP file chooser
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200; FONT <- "Times New Roman"
pkgs <- c("readxl","ggplot2","cowplot","sf","ggspatial","ragg","systemfonts","ggExtra")
miss <- pkgs[!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)]
if(length(miss)) install.packages(miss,repos="https://cloud.r-project.org")
if(any(!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE))) stop("Install required packages first.")
suppressPackageStartupMessages({library(ggplot2);library(cowplot)})
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) stop("Times New Roman not found. Install the font in Windows first.")
# Register the Windows screen font; systemfonts is used by ragg.
if (.Platform$OS.type == "windows") {
  grDevices::windowsFonts(`Times New Roman`=grDevices::windowsFont("TT Times New Roman"))
}
# cowplot otherwise creates a temporary base PDF device (which cannot use
# an arbitrary Windows font family). Use the system-font-aware ragg device.
cowplot::set_null_device("agg")
message("Graphics font: ", FONT, " | cowplot null device: ragg")
roots <- unique(c(Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial")),path.expand("~")))
roots <- roots[nzchar(roots)]; desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop")))
idx <- c(Location=1,Plot=7,Longitude=15,Latitude=16,Elevation=17,SWC=21,pH=23,TN=64,TP=66,SOC=67,DTP=68,DIP=69,DOC=73,NO2=76,DTN=77,NO3=80,NH4=81,AI=114,MAT=115,MAP=116)
expected <- c("Location","Number Plot","lon","lat","Ele","SWC","pH","\u5168\u6C2E%","\u5168\u78F7\u542B\u91CFg/kg","\u6709\u673A\u78B3\u542B\u91CFg/kg","\u6EB6\u89E3\u6027\u603B\u78F7\u542B\u91CFmg/kg","\u6EB6\u89E3\u6027\u65E0\u673A\u78F7\u542B\u91CFmg/kg","\u6837\u54C1\u4E2DDOC\u542B\u91CF(mg/kg)","\u4E9A\u785D\u6C2E\u542B\u91CFmg/kg","\u6837\u54C1\u4E2D\u53EF\u6EB6\u6027\u603B\u6C2E\u542B\u91CF(mg/kg)","\u785D\u6001\u6C2E\u542B\u91CFmg/kg","\u94F5\u6001\u6C2E\u542B\u91CFmg/kg","AI","MAT","MAP")
# STEP 1: Choose the actual .shp file (NOT a folder). Read it immediately.
if (!nzchar(SHP_FILE)) {
  message("STEP 1: Select the Xinjiang .shp file itself (e.g. xjline.shp).")
  if (.Platform$OS.type == "windows") {
    SHP_FILE <- utils::choose.files(default="*.shp", caption="STEP 1 - Select the Xinjiang .shp file", multi=FALSE,
      filters=matrix(c("ESRI Shapefile (*.shp)","*.shp"), ncol=2, byrow=TRUE))
  } else SHP_FILE <- file.choose()
}
if (length(SHP_FILE)!=1L || is.na(SHP_FILE) || !nzchar(SHP_FILE)) stop("SHP selection cancelled.",call.=FALSE)
if (!file.exists(SHP_FILE) || dir.exists(SHP_FILE) || tolower(tools::file_ext(SHP_FILE))!="shp")
  stop("Select the actual .shp file, not a directory or companion file: ",SHP_FILE,call.=FALSE)
SHP_FILE <- normalizePath(SHP_FILE,winslash="/",mustWork=TRUE)
message("Reading SHP: ",SHP_FILE)
shp <- tryCatch(sf::st_read(SHP_FILE,quiet=TRUE),error=function(e) stop("SHP read failed: ",conditionMessage(e),"\nKeep the .shp, .shx, .dbf and .prj files together.",call.=FALSE))
if (!nrow(shp)) stop("The SHP has no features.",call.=FALSE)
if (is.na(sf::st_crs(shp))) stop("The SHP CRS is missing. Restore its original .prj file; do not guess the coordinate system.",call.=FALSE)
shp <- shp[!sf::st_is_empty(shp),,drop=FALSE]
if (!nrow(shp)) stop("The SHP has no nonempty geometry.",call.=FALSE)
message("SHP read successfully: ",nrow(shp)," features | ",paste(unique(as.character(sf::st_geometry_type(shp))),collapse=", "))
# STEP 2: Read Excel separately, after successful map import.
# Validate Excel content, not just filename extension.
read_checked_workbook <- function(path) {
  if(length(path)!=1L || is.na(path) || !nzchar(path)) stop("Excel selection cancelled.")
  if(!file.exists(path) || dir.exists(path)) stop("Excel file does not exist: ",path)
  if(startsWith(basename(path),"~$")) stop("This is an Excel temporary lock file. Select the original workbook.")
  ext <- tolower(tools::file_ext(path))
  if(!ext %in% c("xlsx","xls")) stop("Select the original .xlsx or .xls workbook, not an R script or map file.")
  reader <- if(ext=="xlsx") readxl::read_xlsx else readxl::read_xls
  tab <- tryCatch(as.data.frame(reader(path, sheet="Sheet1",
    range=readxl::cell_limits(c(2L,1L),c(NA,116L)),
    col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE),
    error=function(e) stop("Cannot read Sheet1 as ",ext,": ",conditionMessage(e),call.=FALSE))
  if(nrow(tab)<2L || ncol(tab)<116L) stop("Sheet1 does not contain the expected data table.")
  h <- trimws(as.character(unlist(tab[1,],use.names=FALSE)))
  if(!identical(unname(h[idx]),expected)) {
    print(data.frame(index=unname(idx),expected=expected,actual=unname(h[idx])))
    stop("Wrong workbook or header layout. Select the original 2026 data table.",call.=FALSE)
  }
  tab
}
# Automatic lookup of the exact original filename only; never select an arbitrary Excel file.
if(!nzchar(DATA_FILE)) {
  hits <- unique(file.path(desktops,DATA_NAME))
  hits <- hits[file.exists(hits) & !dir.exists(hits)]
  if(length(hits)) DATA_FILE <- hits[1]
}
repeat {
  if(!nzchar(DATA_FILE)) {
    message("STEP 2: Select the ORIGINAL Excel workbook: ",DATA_NAME)
    if(.Platform$OS.type=="windows") {
      def <- desktops[dir.exists(desktops)]
      def <- if(length(def)) file.path(def[1],"*.xlsx") else "*.xlsx"
      picked <- utils::choose.files(default=def,caption="Step 2 - Select original Excel data workbook",
        multi=FALSE,filters=matrix(c("Excel workbook (*.xlsx)","*.xlsx","Excel workbook (*.xls)","*.xls"),ncol=2,byrow=TRUE))
    } else picked <- file.choose()
    if(length(picked)!=1L || is.na(picked) || !nzchar(picked)) stop("Excel selection cancelled. Run again and select the original workbook.",call.=FALSE)
    DATA_FILE <- picked
  }
  message("Checking Excel: ", DATA_FILE)
  raw <- tryCatch(read_checked_workbook(DATA_FILE),error=function(e){message("Excel validation failed: ",conditionMessage(e));NULL})
  if(!is.null(raw)) break
  DATA_FILE <- ""
  message("Please select the correct original Excel workbook in the next window.")
}
DATA_FILE <- normalizePath(DATA_FILE,winslash="/",mustWork=TRUE)
message("Excel validated successfully: ",DATA_FILE," | Sheet1 headers verified.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure_S1_UNIFIED_",format(Sys.time(),"%Y%m%d_%H%M%S")));dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
# 1. Use the validated Excel data already read in STEP 2. No species-level pseudoreplication.
raw<-raw[-1,,drop=FALSE]
clean<-function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num<-function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numerical cells in ",k,": Excel rows ",paste(which(bad)+2L,collapse=", "));v}
rows<-data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
meas<-setdiff(names(idx),c("Location","Plot"));for(k in meas)rows[[k]]<-num(raw[[idx[k]]],k)
blank<-is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,meas]))==0;rows<-rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot))stop("Missing plot ID or Location.")
# Repeated values represent the same plot. Conflicts are set to NA ONLY for the affected variable.
# No arbitrary coordinate averaging, no NPP-driven exclusions, no statistical outlier deletion.
grp<-split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE))
d<-do.call(rbind,lapply(grp,function(ii){a<-rows[ii,,drop=FALSE];v<-lapply(a[,meas,drop=FALSE],function(x)unique(x[is.finite(x)]));o<-data.frame(Location=a$Location[1],Plot=a$Plot[1]);for(k in meas)o[[k]]<-if(length(v[[k]])==1)v[[k]][1] else NA_real_;o$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");o}));rownames(d)<-NULL
if(anyDuplicated(d$Plot))stop("Duplicate plot IDs across Locations; verify IDs.")
z<-function(x){s<-sd(x,na.rm=TRUE);if(!is.finite(s)||s==0)stop("Zero or invalid variance.");(x-mean(x,na.rm=TRUE))/s}
d$Dryness<-z(-d$AI);d$Lon<-z(d$Longitude);d$Lat<-z(d$Latitude);d$DIN<-d$NO2+d$NO3+d$NH4
utils::write.csv(d[nzchar(d$Conflict),c("Location","Plot","Conflict")],file.path(OUT,"Plot_conflicts.csv"),row.names=FALSE,fileEncoding="UTF-8")
# 2. Draw the ORIGINAL user SHP; optional fill only from validated geometry.
# Work in a metric CRS for GEOS polygonization; retain original outline.
prj <- sf::st_crs(4326)
metric <- sf::st_crs("+proj=aea +lat_1=35 +lat_2=48 +lat_0=42 +lon_0=85 +datum=WGS84 +units=m +no_defs")
shp_ll <- sf::st_transform(shp,prj)
md <- d[complete.cases(d[,c("Longitude","Latitude","Dryness")]),,drop=FALSE]
if (!nrow(md)) stop("No valid map coordinates and Dryness.")
pts <- sf::st_as_sf(md,coords=c("Longitude","Latitude"),crs=4326)
# No artificial closure, buffer or convex hull. If linework does not form
# a sufficiently complete polygon, use the original outline without fill.
make_fill <- function(shp) {
  tryCatch({
    g <- sf::st_geometry(sf::st_transform(shp,metric))
    g <- sf::st_make_valid(g)
    gt <- as.character(sf::st_geometry_type(g))
    if (all(gt %in% c("POLYGON","MULTIPOLYGON"))) {
      pp <- sf::st_union(g)
    } else if (all(gt %in% c("LINESTRING","MULTILINESTRING"))) {
      network <- sf::st_union(g)
      pp <- suppressWarnings(sf::st_collection_extract(sf::st_polygonize(network),"POLYGON"))
      if (!length(pp) || all(sf::st_is_empty(pp))) stop("No closed polygon in original linework.")
      pp <- sf::st_union(pp)
      # Require that almost all original linework is represented by the
      # generated polygon boundary; reject incomplete/partial fills.
      total_length <- sum(as.numeric(sf::st_length(network)))
      leftover <- sf::st_difference(network,sf::st_boundary(pp))
      leftover_length <- sum(as.numeric(sf::st_length(leftover)))
      if (!is.finite(total_length) || total_length<=0 ||
          !is.finite(leftover_length) || leftover_length/total_length>.02)
        stop("Original boundary is not sufficiently closed for reliable filling.")
    } else stop("Mixed geometry: using original outline only.")
    if (!length(pp) || any(sf::st_is_empty(pp)) || !all(sf::st_is_valid(pp)))
      stop("Invalid polygon fill.")
    bb <- sf::st_bbox(g)
    bbox_area <- as.numeric((bb["xmax"]-bb["xmin"])*(bb["ymax"]-bb["ymin"]))
    area_ratio <- sum(as.numeric(sf::st_area(pp)))/bbox_area
    if (!is.finite(area_ratio) || area_ratio<.10 || area_ratio>1.001)
      stop("Polygon area is inconsistent with the original map extent.")
    message("Map fill: validated polygon from original SHP.")
    sf::st_sf(geometry=sf::st_transform(pp,prj))
  },error=function(e){message("Map fill skipped; original SHP outline retained: ",conditionMessage(e));NULL})
}
map_fill <- make_fill(shp)
map_layers <- list()
if (!is.null(map_fill)) map_layers <- list(geom_sf(data=map_fill,fill="#E6ECE8",colour=NA))
map_layers <- c(map_layers,list(geom_sf(data=shp_ll,fill=NA,colour="#344951",linewidth=.52,linejoin="round")))
# Tight extent based on real map and sampling locations, not guessed bounds.
mb <- sf::st_bbox(shp_ll); pbbox <- sf::st_bbox(pts)
map_x <- range(c(mb[c("xmin","xmax")],pbbox[c("xmin","xmax")]))
map_y <- range(c(mb[c("ymin","ymax")],pbbox[c("ymin","ymax")]))
map_x <- map_x + c(-1,1)*diff(map_x)*.035
map_y <- map_y + c(-1,1)*diff(map_y)*.045
# 3. Standardized slopes, OLS with longitude/latitude, Location-clustered CR1 SEs.
# Same response and predictor scaling over available plots, before spatial complete cases.
# Inference uses t(G-1). Raw climate associations are descriptive, not causal.
vars<-c("MAT","MAP","SWC","pH","TN","TP","DOC","DIN","DIP")
fit_effect<-function(k,exclude=rep(FALSE,nrow(d))){
 a<-data.frame(y=z(d[[k]]),Dryness=d$Dryness,Lon=d$Lon,Lat=d$Lat,Location=d$Location);a<-a[!exclude & complete.cases(a),];m<-lm(y~Dryness+Lon+Lat,data=a);X<-model.matrix(m);n<-nrow(X);p<-ncol(X);G<-length(unique(a$Location));if(qr(X)$rank<p||G<3||n<=p)stop("Model not identifiable: ",k)
 bread<-solve(crossprod(X));U<-rowsum(X*as.numeric(residuals(m)),a$Location,reorder=FALSE);V<-G/(G-1)*(n-1)/(n-p)*bread%*%crossprod(U)%*%bread
 b<-coef(m)["Dryness"];se<-sqrt(max(V["Dryness","Dryness"],0));crit<-qt(.975,G-1);pv<-if(se>0)2*pt(-abs(b/se),G-1) else NA_real_
 data.frame(variable=k,beta=unname(b),lo=unname(b-crit*se),hi=unname(b+crit*se),p=unname(pv),n=n,Locations=G)
}
effects<-do.call(rbind,lapply(vars,fit_effect));effects$q<-p.adjust(effects$p,"BH");effects$variable<-factor(effects$variable,levels=rev(vars));effects$group<-rep(c("Climate","Water","Soil properties","Available resources"),c(2,1,3,3))
utils::write.csv(effects,file.path(OUT,"S1c_effects.csv"),row.names=FALSE)
# 4. Pairwise Spearman correlation; BH over 45 unique pairs. Descriptive, not spatially adjusted.
resvars<-c("SWC","DOC","SOC","TN","DIN","DTN","TP","DIP","DTP","pH")
cr<-do.call(rbind,lapply(seq_along(resvars),function(i){if(i==1)return(NULL);do.call(rbind,lapply(seq_len(i-1),function(j){a<-d[,c(resvars[j],resvars[i])];a<-a[complete.cases(a),];m<-suppressWarnings(cor.test(a[[1]],a[[2]],method="spearman",exact=FALSE));data.frame(i=i,j=j,r=unname(m$estimate),p=m$p.value,n=nrow(a))}))}))
cr$q<-p.adjust(cr$p,"BH");utils::write.csv(cr,file.path(OUT,"S1d_Spearman.csv"),row.names=FALSE)
heat<-rbind(cr,data.frame(i=seq_along(resvars),j=seq_along(resvars),r=1,p=NA,n=NA,q=NA));heat$label<-ifelse(heat$i==heat$j,"1",sprintf("%.2f",heat$r));heat$star<-ifelse(!is.na(heat$q)&heat$q<.05,"*","")
# 5. Editorial graphics. One assembled grob, one page per output device.
ink<-"#253744";teal<-"#20868A";gold<-"#C18A43";blue<-"#4077A4";purple<-"#80609B";strip<-"#E8EEF0"
base<-theme_classic(base_size=8.8,base_family=FONT)+theme(text=element_text(colour="#202020"),axis.title=element_text(size=9.3),axis.text=element_text(size=8.1,colour="#222222"),axis.line=element_line(linewidth=.35),axis.ticks=element_line(linewidth=.35),axis.ticks.length=grid::unit(1.1,"mm"),plot.margin=margin(1,3,1,3),legend.title=element_text(size=7.7),legend.text=element_text(size=7.3),legend.margin=margin(0,0,0,0),legend.box.margin=margin(0,0,0,0),legend.key.height=grid::unit(2.8,"mm"),legend.key.width=grid::unit(10,"mm"))
# Use the same extreme-AI screen for panels a and b display only.
# Analytical models in c and d still use the full data unless stated otherwise.
qq <- quantile(d$AI[is.finite(d$AI)],c(.25,.75),names=FALSE,type=7)
fence <- c(qq[1]-3*diff(qq),qq[2]+3*diff(qq))
flag_ai <- is.finite(d$AI) & (d$AI<fence[1] | d$AI>fence[2])
audit <- d[flag_ai,c("Location","Plot","AI","Dryness","Elevation"),drop=FALSE]
audit$lower_AI_fence <- rep(fence[1],nrow(audit))
audit$upper_AI_fence <- rep(fence[2],nrow(audit))
utils::write.csv(audit,file.path(OUT,"S1ab_extreme_AI_exclusions.csv"),row.names=FALSE,fileEncoding="UTF-8")
message("Panels a/b: extreme AI exclusions (3 IQR): ",paste(audit$Plot,collapse=", "),
        " | AI fences: ",paste(round(fence,5),collapse=" to "))

# a/b: IDENTICAL standardized Dryness definition and IDENTICAL display range.
# To prevent one extreme wet observation from compressing the display,
# the colour scale for a and b is anchored to the non-extreme observations.
drypal <- c("#16789D", "#60AEB0", "#E7D6A0", "#EAA24E", "#CB4B2B")
dry_ref <- d$Dryness[is.finite(d$Dryness) & !flag_ai]
if(length(dry_ref)<3L) dry_ref <- d$Dryness[is.finite(d$Dryness)]
dry_limits <- range(dry_ref)
dry_knots <- as.numeric(quantile(dry_ref,c(0,.025,.50,.75,1),names=FALSE,type=7))
dry_values <- scales::rescale(dry_knots,from=dry_limits)
if(any(diff(dry_values)<=0)) dry_values <- seq(0,1,length.out=length(drypal))
dry_breaks <- sort(unique(c(dry_limits[1],pretty(dry_limits,n=5),dry_limits[2])))
dry_breaks <- dry_breaks[dry_breaks>=dry_limits[1] & dry_breaks<=dry_limits[2]]
dry_breaks <- dry_breaks[c(TRUE,diff(dry_breaks)>.28)]
shared_dry_scale <- function(show_legend=TRUE) {
  scale_fill_gradientn(colours=drypal,values=dry_values,limits=dry_limits,
    oob=scales::squish,
    breaks=dry_breaks,labels=function(x)formatC(x,format="f",digits=1),
    name="Dryness (standardized)",
    guide=if(show_legend) guide_colourbar(title.position="top",
      barwidth=grid::unit(39,"mm"),barheight=grid::unit(2.0,"mm")) else "none")
}
utils::write.csv(data.frame(Location=d$Location,Plot=d$Plot,AI=d$AI,Dryness=d$Dryness,ExtremeAI=flag_ai),
  file.path(OUT,"S1_shared_Dryness.csv"),row.names=FALSE,fileEncoding="UTF-8")
utils::write.csv(data.frame(AI_mean=mean(d$AI,na.rm=TRUE),AI_SD=sd(d$AI,na.rm=TRUE),
  Dryness_min=dry_limits[1],Dryness_max=dry_limits[2]),
  file.path(OUT,"S1_Dryness_reference.csv"),row.names=FALSE)
pts_ab <- pts[!flag_ai[match(pts$Plot,d$Plot)],,drop=FALSE]
pa <- ggplot()+map_layers+
  geom_sf(data=pts_ab,aes(fill=Dryness),shape=21,colour="white",stroke=.23,size=1.68,alpha=.98)+
  shared_dry_scale(TRUE)+
  ggspatial::annotation_scale(location="br",width_hint=.14,text_family=FONT,
    text_cex=.57,line_width=.27,pad_x=grid::unit(1.4,"mm"),pad_y=grid::unit(1.4,"mm"))+
  ggspatial::annotation_north_arrow(location="tr",which_north="grid",
    height=grid::unit(6,"mm"),width=grid::unit(4,"mm"),
    pad_x=grid::unit(2,"mm"),pad_y=grid::unit(2,"mm"),
    style=ggspatial::north_arrow_minimal(text_family=FONT,text_size=6))+
  scale_x_continuous(breaks=seq(75,95,5))+
  scale_y_continuous(breaks=seq(34,50,4))+
  coord_sf(crs=prj,datum=sf::st_crs(4326),xlim=map_x,ylim=map_y,expand=FALSE)+base+
  theme(panel.background=element_rect(fill="white",colour=NA),
    panel.border=element_rect(fill=NA,colour="#344951",linewidth=.38),
    panel.grid=element_blank(),axis.title=element_blank(),
    axis.text=element_text(size=7.5),axis.ticks=element_line(linewidth=.28),
    axis.ticks.length=grid::unit(.8,"mm"),legend.position="bottom",
    legend.direction="horizontal",axis.line=element_blank(),
    legend.spacing.y=grid::unit(0,"mm"),plot.margin=margin(0,1,0,1))
# Panels a and b use the same precomputed extreme-AI display exclusions.
# Sensitivity table for panel c; the plotted estimates remain full-sample.
if(any(flag_ai)) {
  sensitivity <- do.call(rbind,lapply(vars,function(k)fit_effect(k,exclude=flag_ai)))
  sensitivity$q <- p.adjust(sensitivity$p,"BH")
  utils::write.csv(sensitivity,file.path(OUT,"S1c_sensitivity_without_extreme_AI.csv"),row.names=FALSE)
}
bd <- d[!flag_ai & complete.cases(d[,c("Dryness","Elevation")]),,drop=FALSE]
if(nrow(bd)<3L) stop("Not enough valid observations for panel b.")
# Check that panel b has inherited the original Dryness exactly.
stopifnot(isTRUE(all.equal(bd$Dryness,d$Dryness[match(bd$Plot,d$Plot)])))
bd$Elevation_km <- bd$Elevation/1000
xr <- range(bd$Dryness)+c(-1,1)*diff(range(bd$Dryness))*.08
 yr <- range(bd$Elevation_km)+c(-1,1)*diff(range(bd$Elevation_km))*.07
pb0 <- ggplot(bd,aes(Dryness,Elevation_km))+
  geom_point(aes(fill=Dryness),shape=21,colour="white",stroke=.22,size=1.62,alpha=.98)+
  shared_dry_scale(FALSE)+
  scale_x_continuous(limits=xr,expand=c(0,0),breaks=scales::breaks_pretty(n=4))+
  scale_y_continuous(limits=yr,expand=c(0,0),breaks=scales::breaks_pretty(n=4))+
  labs(x="Dryness (standardized)",y="Elevation (km)")+base+theme(plot.margin=margin(0,0,1,0))
# The marginal grob is constructed inside build_grob() on an active ragg device.
# c: colour distinguishes resource groups; hollow = q >= 0.05; actual confidence intervals.
cols<-c("Climate"=ink,"Water"=blue,"Soil properties"=purple,"Available resources"=teal)
# Visually separate the four resource groups without altering their order.
y_positions <- c(10.1,9.1,7.8,6.5,5.5,4.5,3.2,2.2,1.2)
effects$ypos <- y_positions[match(as.character(effects$variable),vars)]
pc <- ggplot(effects,aes(beta,ypos,colour=group))+
  geom_vline(xintercept=0,colour="#A0A4A6",linewidth=.30,linetype="dashed")+
  geom_segment(aes(x=lo,xend=hi,yend=ypos),linewidth=.48,lineend="round")+
  geom_point(aes(fill=ifelse(q<.05,as.character(group),"Not significant")),shape=21,size=1.95,stroke=.49)+
  scale_colour_manual(values=cols)+scale_fill_manual(values=c(cols,"Not significant"="white"))+
  scale_y_continuous(breaks=rev(y_positions),labels=rev(vars),expand=expansion(add=.55))+
  scale_x_continuous(breaks=scales::breaks_pretty(n=4),expand=expansion(mult=.07))+
  labs(x=expression("Standardized dryness effect ("*beta*")"),y=NULL)+base+
  theme(legend.position="none",axis.ticks.y=element_blank(),axis.line.y=element_blank())
# d: remove the redundant self-correlations and use the 9x9 strict triangle.
# Every one of the original 45 unique pairwise correlations remains visible.
heat <- cr
heat$label <- sprintf("%.2f",heat$r)
heat$font <- ifelse(!is.na(heat$q)&heat$q<.05,"bold","plain")
heat$light_text <- heat$r >= .70 | heat$r <= -.75
pd <- ggplot(heat,aes(j,i,fill=r))+
  geom_tile(colour="white",linewidth=.23)+
  geom_text(aes(label=label,colour=light_text,fontface=font),family=FONT,size=2.04)+
  scale_colour_manual(values=c("TRUE"="white","FALSE"="#202B31"),guide="none")+
  scale_fill_gradient2(low="#276DA5",mid="#FAFAF7",high="#B33C32",limits=c(-1,1),
    breaks=c(-1,-.5,0,.5,1),name=expression(rho),
    guide=guide_colourbar(title.position="left",barwidth=grid::unit(31,"mm"),barheight=grid::unit(2.1,"mm")))+
  scale_x_continuous(breaks=1:9,labels=resvars[1:9],limits=c(.5,9.5),expand=c(0,0))+
  scale_y_reverse(breaks=2:10,labels=resvars[2:10],limits=c(10.5,1.5),expand=c(0,0))+
  coord_fixed()+base+theme(axis.title=element_blank(),axis.line=element_blank(),axis.ticks=element_blank(),
    axis.text.x=element_text(angle=45,hjust=1,vjust=1,size=7.1,margin=margin(t=1)),
    axis.text.y=element_text(size=7.5,margin=margin(r=1)),legend.position="bottom",
    legend.direction="horizontal",legend.spacing.y=grid::unit(0,"mm"),
    plot.margin=margin(0,0,0,0))
# Thin uniform header bands; distinct labels remain outside the bands.
panel<-function(p,letter,title){wide<-letter%in%c("a","d");ggdraw()+draw_plot(p,x=if(wide).025 else .065,y=0,width=if(wide).975 else .935,height=.915)+draw_grob(grid::rectGrob(gp=grid::gpar(fill=strip,col=NA)),x=.095,y=.925,width=.875,height=.07)+draw_label(title,x=.532,y=.96,fontfamily=FONT,fontface="bold",size=9.0)+draw_label(letter,x=.012,y=.96,hjust=0,fontfamily=FONT,fontface="bold",size=13)}
# Build all grobs on a real temporary ragg device, not on the Windows
# screen device or default base pdf(). ggMarginal can measure fonts/draw
# while constructing its gtable, so never build it on the final PDF device.
build_grob <- function() {
  scratch <- tempfile(pattern="S1_layout_",fileext=".png")
  ragg::agg_png(scratch,width=WIDTH,height=HEIGHT,units="in",res=300,background="white")
  dev <- grDevices::dev.cur()
  on.exit({if(dev %in% grDevices::dev.list()) grDevices::dev.off(dev);unlink(scratch)},add=TRUE)
  message("Building marginal density panel on ragg...")
  pb <- ggExtra::ggMarginal(pb0,type="density",margins="both",size=7,colour=teal,fill="#E7F1EF",alpha=.75,linewidth=.35)
  message("Assembling four panels on ragg...")
  fig <- plot_grid(panel(pa,"a","Spatial distribution"),panel(pb,"b","Environmental coverage"),panel(pc,"c","Environmental responses"),panel(pd,"d","Soil resource associations"),ncol=2,rel_widths=c(1,1),rel_heights=c(1,1))
  ggplot2::ggplotGrob(fig)
}
grob <- build_grob()
# Export raster versions first, so a Cairo PDF problem cannot prevent them.
# Each export draws only once. No base PDF device is used anywhere.
save_one <- function(kind,path) {
  if(kind=="pdf") {
    grDevices::cairo_pdf(path,width=WIDTH,height=HEIGHT,family=FONT,bg="white",onefile=TRUE)
  } else if(kind=="tiff") {
    ragg::agg_tiff(path,width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white")
  } else {
    ragg::agg_png(path,width=WIDTH,height=HEIGHT,units="in",res=300,background="white")
  }
  dev <- grDevices::dev.cur()
  on.exit(if(dev %in% grDevices::dev.list()) grDevices::dev.off(dev),add=TRUE)
  grid::grid.newpage()
  grid::grid.draw(grob)
}
message("Exporting PNG and 1200 dpi TIFF...")
save_one("png",file.path(OUT,"Figure_S1_preview.png"))
save_one("tiff",file.path(OUT,"Figure_S1_1200dpi.tiff"))
pdf_path <- file.path(OUT,"Figure_S1.pdf")
if(capabilities("cairo")) {
  message("Exporting vector PDF with Cairo...")
  tryCatch(save_one("pdf",pdf_path),error=function(e){
    if(file.exists(pdf_path)) unlink(pdf_path)
    warning("PDF export failed: ",conditionMessage(e),". PNG and TIFF were saved successfully.",call.=FALSE)
  })
} else warning("Cairo PDF unavailable. PNG and TIFF were saved successfully.",call.=FALSE)
message("Completed: ",OUT," | All plots: ",nrow(d),"; valid map coordinates: ",nrow(md),"; elevation\u2013dryness pairs: ",nrow(bd))
if(.Platform$OS.type=="windows")shell.exec(normalizePath(file.path(OUT,"Figure_S1_preview.png"),winslash="\\"))
})

})

# ==================== FigureS2 ====================
run_figure("FigureS2", {
# Figure S2 | Robustness of multifunctionality estimates | Workbook-specific version for 2026     10.16(2)(1).xlsx
# Source the ENTIRE script, UTF-8. All figures use real plot-level data.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # Optional explicit full path. Otherwise search Desktop first.
SHEET <- "Sheet1"; HEADER_ROW <- 2L
AI_COLUMN <- 114L # final AI column; alternative: 43L (AI (0.00001)), 48L (ERA5L_AI_2010-2025)
NPP_COLUMN <- 45L # NPP, NOT NPP2010-2025 (column 50)
QUADRATIC <- FALSE # Default linear: small number of independent Locations
N_BOOT <- 499L; MIN_CATEGORY <- 5L
SAVE_FULL_STATS <- TRUE # TRUE only if you also want all diagnostic CSVs and bootstrap sensitivity analyses.
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman" # Change to "Arial" if a sans-serif version is preferred.
set.seed(20261205)
message("FIGURE S2: FINAL - Windows R GUI - starting a fresh run.")
ensure_packages <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)]
  if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
  if(any(!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE))) stop("Required R packages not installed.",call.=FALSE)
}
if(!nzchar(DATA_FILE)) {
  home <- path.expand("~")
  roots <- unique(c(home,Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME)
  hit <- candidates[file.exists(candidates)]
  if(length(hit)) DATA_FILE <- hit[1] else {
    DATA_FILE <- if(.Platform$OS.type=="windows") utils::choose.files(caption="Select original Excel workbook",multi=FALSE,filters=matrix(c("Excel workbook (*.xlsx)","*.xlsx","Excel workbook (*.xls)","*.xls"),ncol=2,byrow=TRUE)) else file.choose()
  }
  if(length(DATA_FILE)!=1L || !tolower(tools::file_ext(DATA_FILE)) %in% c("xlsx","xls")) stop("Select the original Excel workbook.")
}
if(!file.exists(DATA_FILE)) stop("Workbook not found: ",DATA_FILE,call.=FALSE)
ensure_packages("readxl")
OUT_DIR <- tempfile(pattern="Figure_S2_",tmpdir=dirname(DATA_FILE))
if(!dir.create(OUT_DIR,recursive=TRUE)) stop("Cannot create output folder.")
write_out <- function(x,name) {
  if(SAVE_FULL_STATS || grepl("^ERROR",name))
    utils::write.csv(x,file.path(OUT_DIR,name),row.names=FALSE,na="",fileEncoding="UTF-8")
}
# Exactly 116 columns; row 2 is the real header, row 3 onwards are observations.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet=SHEET,range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
if(nrow(raw)<2L || ncol(raw)!=116L) stop("Workbook does not match the inspected Sheet1 structure.")
headers <- trimws(as.character(unlist(raw[1,,drop=FALSE],use.names=FALSE)))
expected <- c(Plot="Number Plot",Location="Location",Longitude="lon",Latitude="lat",NPP=if(NPP_COLUMN==45L) "NPP" else if(NPP_COLUMN==50L) "NPP2010-2025" else stop("Unsupported NPP_COLUMN"),POC="\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg",MAOC="\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg",MBC="MBC\u542B\u91CF(mg/kg)",MBP="\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg",AI=if(AI_COLUMN==114L) "AI" else if(AI_COLUMN==43L) "AI (0.00001)" else if(AI_COLUMN==48L) "ERA5L_AI_2010-2025" else stop("Unsupported AI_COLUMN"))
idx <- c(Plot=7L,Location=1L,Longitude=15L,Latitude=16L,NPP=NPP_COLUMN,POC=71L,MAOC=72L,MBC=79L,MBP=82L,AI=AI_COLUMN)
if(!identical(unname(headers[idx]),unname(expected))) {
  print(data.frame(Variable=names(idx),Expected=unname(expected),Found=headers[idx]));stop("Header mismatch: choose the original workbook.",call.=FALSE)
}
source_dry <- headers[AI_COLUMN]; sign_dry <- -1
write_out(data.frame(Variable=names(idx),Excel_column=unname(idx),Source=unname(expected)),"01_column_mapping.csv")
raw <- raw[-1,,drop=FALSE]; excel_row <- seq_len(nrow(raw))+2L
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad)){write_out(data.frame(Excel_row=excel_row[bad],Variable=k,Original=s[bad]),"ERROR_invalid_numeric.csv");stop("Invalid number in ",k,"; see ERROR_invalid_numeric.csv",call.=FALSE)};v[!is.finite(v)]<-NA_real_;v}
rows <- data.frame(Excel_row=excel_row,Plot=clean(raw[[idx['Plot']]]),Location=clean(raw[[idx['Location']]]),stringsAsFactors=FALSE)
for(k in setdiff(names(idx),c("Plot","Location"))) rows[[k]]<-num(raw[[idx[k]]],k)
# Entirely blank trailing rows may be skipped, but not non-empty rows without IDs.
measure <- setdiff(names(idx),c("Plot","Location"))
empty <- is.na(rows$Plot)&is.na(rows$Location)&rowSums(!is.na(rows[,measure,drop=FALSE]))==0L
rows <- rows[!empty,,drop=FALSE]
if(anyNA(rows$Plot)||anyNA(rows$Location)) stop("A nonempty row lacks Plot or Location.")
funcs <- c("NPP","POC","MAOC","MBC","MBP")
if(any(as.matrix(rows[,c(funcs,"AI")])<0,na.rm=TRUE)) stop("Unexpected negative measurement.")
# Repeated species rows contain repeated plot-level measurements. Collapse exact
# duplicates, never use plant rows as independent samples or weight by species count.
# Where values disagree, exclude the entire plot pending source correction.
key <- interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE)
groups <- split(seq_len(nrow(rows)),key)
qc <- list(); conflict_rows <- list(); plots_list <- vector("list",length(groups))
for(i in seq_along(groups)){
  g <- rows[groups[[i]],,drop=FALSE]
  vals <- lapply(measure,function(k) unique(g[[k]][!is.na(g[[k]])]));names(vals)<-measure
  bad <- names(vals)[vapply(vals,length,integer(1))>1L]
  out <- data.frame(Plot=g$Plot[1],Location=g$Location[1],Species_rows=nrow(g),stringsAsFactors=FALSE)
  for(k in measure) out[[k]] <- if(length(vals[[k]])==1L) vals[[k]][1] else NA_real_
  out$Conflict <- paste(bad,collapse="; ")
  out$Missing <- paste(names(vals)[vapply(vals,length,integer(1))==0L],collapse="; ")
  out$Status <- if(length(bad)) "Conflicting values: excluded" else if(nzchar(out$Missing)) "Incomplete: excluded" else "Included"
  if(length(bad)) conflict_rows[[length(conflict_rows)+1L]]<-g
  plots_list[[i]]<-out
}
all_plots <- do.call(rbind,plots_list)
write_out(all_plots,"02_all_74_plots_QC.csv")
if(length(conflict_rows)) write_out(do.call(rbind,conflict_rows),"03_conflicting_source_rows.csv")
write_out(all_plots[all_plots$Status!="Included",,drop=FALSE],"03_excluded_plots.csv")
d <- all_plots[all_plots$Status=="Included",c("Plot","Location",measure),drop=FALSE]
cat("Species records: ",nrow(rows),"; unique plots: ",nrow(all_plots),"; complete before conflicts: ",sum(!nzchar(all_plots$Missing)),"; included: ",nrow(d),"\n",sep="")
if(nrow(d)<15L) stop("Too few complete non-conflicting plots; check QC.")
d$Dryness_raw <- -d$AI
if(any(abs(d$Longitude)>180)||any(abs(d$Latitude)>90))stop("Invalid coordinates.")
d$Location <- factor(d$Location)
d$PlotID <- interaction(d$Location,d$Plot,drop=TRUE)
stopifnot(!anyDuplicated(d$PlotID),all(complete.cases(d)))
if(nlevels(d$Location)<2L)stop("Too few independent Locations.")
ensure_packages(c("lme4","ggplot2","cowplot","ragg","systemfonts"))
suppressPackageStartupMessages(library(lme4))
z <- function(v) { if(!is.finite(sd(v)) || sd(v)==0) stop("A required numeric variable has zero variance."); as.numeric(scale(v)) }
d$Dryness <- z(d$Dryness_raw); d$Lon <- z(d$Longitude); d$Lat <- z(d$Latitude)
if(qr(cbind(1,d$Dryness,d$Lon,d$Lat))$rank<4) stop("Dryness and spatial covariates are exactly collinear.")
if(nlevels(d$Location)<15) warning("Fewer than 15 Locations: cluster-level uncertainty may be substantial.")
if(nrow(d)<30) warning("Small common sample: use particular caution interpreting fitted patterns.")
cat("Complete plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# Z scores are calculated ONCE, on exactly the same common sample.
for(k in funcs) d[[paste0("Z_",k)]] <- z(d[[k]])
d$Plant <- d$Z_NPP
d$Soil <- (d$Z_POC+d$Z_MAOC)/2
d$Microbe <- (d$Z_MBC+d$Z_MBP)/2
dims <- c("Plant","Soil","Microbe")
D <- as.matrix(d[,dims]); d$EMF <- rowMeans(D)
d$EMF_5equal <- rowMeans(d[,paste0("Z_",funcs)])
d$FBG <- d$EMF-apply(D,1,min)
d$FSD <- apply(D,1,sd)
# Rank sensitivity: put all dimensions on the same empirical percentile scale.
# This checks whether unequal dimension variances influence bottleneck identity.
percentile <- function(v) (rank(v,ties.method="average")-.5)/length(v)
P <- apply(D,2,percentile)
colnames(P) <- dims
d$FBG_rank <- rowMeans(P)-apply(P,1,min)
weak_weights <- function(M) {
  w <- 1*(abs(M-apply(M,1,min)) < 1e-10)
  w/rowSums(w)
}
W <- weak_weights(D); W_rank <- weak_weights(P)
colnames(W) <- colnames(W_rank) <- dims
for(k in dims) {d[[paste0("Weak_",k)]] <- W[,k]; d[[paste0("RankWeak_",k)]] <- W_rank[,k]}
write_out(d,"04_plot_function_scores.csv")
write_out(data.frame(Dimension=dims, SD=apply(D,2,sd), Weakest_count=colSums(W), Rank_weakest_count=colSums(W_rank)),"05_dimension_diagnostics.csv")

# 2. Robustness models: exactly the Figure 2 ML mixed model and common sample.
# No new outlier screen. No changes to the standardization reference.
suppressPackageStartupMessages({library(ggplot2);library(cowplot)})
fit_slope <- function(y,label) {
  a <- d; a$Response <- as.numeric(y)
  if(sd(a$Response)==0) return(data.frame(label=label,beta=0,lo=NA_real_,hi=NA_real_,p=NA_real_,singular=NA))
  m <- if(any(table(a$Location)>1)) lme4::lmer(Response~Dryness+Lon+Lat+(1|Location),data=a,REML=FALSE) else lm(Response~Dryness+Lon+Lat,data=a)
  b <- if(inherits(m,"merMod")) lme4::fixef(m) else coef(m)
  se <- sqrt(diag(as.matrix(vcov(m))))["Dryness"]
  v <- unname(b["Dryness"]); se <- unname(se)
  data.frame(label=label,beta=v,lo=v-1.96*se,hi=v+1.96*se,p=if(se>0)2*pnorm(-abs(v/se)) else NA_real_,singular=if(inherits(m,"merMod"))lme4::isSingular(m) else FALSE)
}
# a: Spearman associations among the five original indicators.
cr <- do.call(rbind,lapply(2:5,function(i)do.call(rbind,lapply(seq_len(i-1),function(j){
  m <- suppressWarnings(cor.test(d[[funcs[i]]],d[[funcs[j]]],method="spearman",exact=FALSE))
  data.frame(i=i,j=j,r=unname(m$estimate),p=m$p.value)
}))))
cr$q <- p.adjust(cr$p,"BH"); cr$label <- sprintf("%.2f",cr$r)
cr$face <- ifelse(cr$q<.05,"bold","plain"); cr$light <- abs(cr$r)>.65
write_out(cr,"S2a_indicator_correlations.csv")
# b: agreement of alternative weights; original indicator z-scores not re-scaled.
rho <- unname(cor(d$EMF,d$EMF_5equal,method="spearman"))
write_out(data.frame(Plot=d$Plot,EMF_3domains=d$EMF,EMF_5indicators=d$EMF_5equal),"S2b_weighting_scores.csv")
# c: retain domain balance after leaving an indicator out. When NPP is omitted,
# the plant domain disappears, so the other two domains receive equal weight.
responses <- list("3 domains"=d$EMF,"5 indicators"=d$EMF_5equal)
for(k in funcs) {
  keep <- setdiff(funcs,k)
  blocks <- list(intersect(keep,"NPP"),intersect(keep,c("POC","MAOC")),intersect(keep,c("MBC","MBP")))
  blocks <- Filter(length,blocks)
  scores <- sapply(blocks,function(v)rowMeans(d[,paste0("Z_",v),drop=FALSE]))
  responses[[paste("Without",k)]] <- rowMeans(scores)
}
eff <- do.call(rbind,lapply(names(responses),function(k)fit_slope(responses[[k]],k)))
eff$group <- ifelse(eff$label=="3 domains","Primary",ifelse(eff$label=="5 indicators","Alternative","Leave-one-out"))
eff$q <- p.adjust(eff$p,"BH")
write_out(eff,"S2c_dryness_effects.csv")
# d: relative percentile thresholds within each functional domain.
# Score = proportion of three domains reaching their own percentile threshold.
# ML linear mixed model estimates change in fraction per 1 SD Dryness.
# Pointwise intervals are NOT simultaneous and thresholds are not independent.
thresholds <- seq(.10,.90,by=.05)
tr <- do.call(rbind,lapply(thresholds,function(t){
  y <- rowMeans(P>=t); cbind(threshold=t,fit_slope(y,sprintf("%.2f",t)))
}))
tr$q <- p.adjust(tr$p,"BH")
write_out(tr,"S2d_percentile_threshold_effects.csv")
# 3. Graphics, matching S1 and the six main figures.
if(.Platform$OS.type=="windows") grDevices::windowsFonts(Times=grDevices::windowsFont("TT Times New Roman"))
fontdb <- systemfonts::system_fonts()
if(!any(tolower(fontdb$family)==tolower(FONT))) { warning("Times New Roman unavailable; using serif."); FONT <- "serif" }
ink <- "#354B5A"; teal <- "#20868A"; gold <- "#C18A43"; blue <- "#4077A4"; strip <- "#E8EEF0"
base <- theme_classic(base_size=8.8,base_family=FONT)+theme(text=element_text(colour="#202020"),axis.title=element_text(size=9.2),axis.text=element_text(size=8.1,colour="#202020"),axis.line=element_line(linewidth=.42),axis.ticks=element_line(linewidth=.36),axis.ticks.length=grid::unit(1.1,"mm"),plot.margin=margin(2,4,1,3),legend.title=element_text(size=7.6),legend.text=element_text(size=7.3))
pa <- ggplot(cr,aes(j,i,fill=r))+geom_tile(colour="white",linewidth=.5)+geom_text(aes(label=label,fontface=face,colour=light),size=3.0,family=FONT)+scale_colour_manual(values=c("TRUE"="white","FALSE"="#25313A"),guide="none")+scale_fill_gradient2(low="#3277A8",mid="#FAFAF7",high="#B33C32",limits=c(-1,1),breaks=c(-1,0,1),name=expression(rho),guide=guide_colourbar(title.position="left",barwidth=grid::unit(30,"mm"),barheight=grid::unit(2.2,"mm")))+scale_x_continuous(breaks=1:4,labels=funcs[1:4],expand=expansion(add=.5))+scale_y_reverse(breaks=2:5,labels=funcs[2:5],expand=expansion(add=.5))+coord_fixed()+base+theme(axis.title=element_blank(),axis.line=element_blank(),axis.ticks=element_blank(),legend.position="bottom",legend.margin=margin(0,0,0,0))
lims <- range(c(d$EMF,d$EMF_5equal)); lims <- lims+c(-1,1)*diff(lims)*.06
pb <- ggplot(d,aes(EMF,EMF_5equal))+geom_abline(slope=1,intercept=0,colour="#999999",linetype="dashed",linewidth=.45)+geom_point(shape=21,fill=teal,colour="white",size=2.1,stroke=.25,alpha=.86)+annotate("text",x=lims[1]+.06*diff(lims),y=lims[2]-.07*diff(lims),label=sprintf("Spearman rho = %.2f",rho),hjust=0,vjust=1,family=FONT,size=2.9)+coord_equal(xlim=lims,ylim=lims,expand=FALSE)+labs(x="Three-domain EMF",y="Five-indicator EMF")+base
# Forest effect units are average original indicator SD per Dryness SD.
eff$label <- factor(eff$label,levels=rev(names(responses)))
cols <- c(Primary=ink,Alternative=gold,`Leave-one-out`=teal)
pc <- ggplot(eff,aes(beta,label,colour=group))+geom_vline(xintercept=0,linetype="dashed",colour="#999999",linewidth=.4)+geom_segment(aes(x=lo,xend=hi,yend=label),linewidth=.6)+geom_point(aes(fill=group),shape=21,size=2.3,stroke=.3,colour="white")+scale_colour_manual(values=cols)+scale_fill_manual(values=cols)+labs(x=expression("Dryness coefficient ("*beta*")"),y=NULL)+base+theme(legend.position="none",axis.ticks.y=element_blank(),axis.line.y=element_blank())
pd <- ggplot(tr,aes(threshold*100,beta))+geom_hline(yintercept=0,colour="#999999",linetype="dashed",linewidth=.4)+geom_ribbon(aes(ymin=lo,ymax=hi),fill=blue,alpha=.17)+geom_line(colour=blue,linewidth=.85)+geom_point(colour=blue,size=1.2)+scale_x_continuous(breaks=c(10,30,50,70,90))+labs(x="Relative percentile threshold (%)",y=expression("Dryness coefficient ("*beta*")"))+base
panel <- function(p,letter,title) ggdraw()+draw_plot(p,x=.035,y=0,width=.965,height=.905)+draw_grob(grid::rectGrob(gp=grid::gpar(fill=strip,col=NA)),x=.09,y=.925,width=.88,height=.07)+draw_label(title,x=.53,y=.96,fontfamily=FONT,fontface="bold",size=9.0)+draw_label(letter,x=.012,y=.96,hjust=0,fontfamily=FONT,fontface="bold",size=13)
# Build on ragg (never on the Windows GUI/default PDF device).
build <- function(){
  scratch <- tempfile(fileext=".png"); ragg::agg_png(scratch,width=WIDTH,height=HEIGHT,units="in",res=300,background="white"); dev <- grDevices::dev.cur()
  on.exit({grDevices::dev.off(dev);unlink(scratch)},add=TRUE)
  ggplotGrob(plot_grid(panel(pa,"a","Indicator associations"),panel(pb,"b","Weighting agreement"),panel(pc,"c","Leave-one-out sensitivity"),panel(pd,"d","Threshold sensitivity"),ncol=2))
}
grob <- build()
save_one <- function(kind,path){
  if(kind=="pdf")grDevices::cairo_pdf(path,width=WIDTH,height=HEIGHT,family=FONT,bg="white",onefile=TRUE) else if(kind=="tiff")ragg::agg_tiff(path,width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white") else ragg::agg_png(path,width=WIDTH,height=HEIGHT,units="in",res=300,background="white")
  dev<-grDevices::dev.cur();on.exit(grDevices::dev.off(dev),add=TRUE);grid::grid.newpage();grid::grid.draw(grob)
}
save_one("png",file.path(OUT_DIR,"Figure_S2_preview.png"));save_one("tiff",file.path(OUT_DIR,"Figure_S2_1200dpi.tiff"))
if(capabilities("cairo"))tryCatch(save_one("pdf",file.path(OUT_DIR,"Figure_S2.pdf")),error=function(e)warning("PDF export failed; PNG/TIFF retained: ",conditionMessage(e)))
message("Completed: ",OUT_DIR," | Plots: ",nrow(d)," | Locations: ",nlevels(d$Location))
if(.Platform$OS.type=="windows")shell.exec(normalizePath(file.path(OUT_DIR,"Figure_S2_preview.png"),winslash="\\"))
})

})

# ==================== FigureS3 ====================
run_figure("FigureS3", {
# Figure S3 | Robustness of plant-soil carbon associations (H1)
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
set.seed(20261205)
message("Figure S3 | Carbon-input robustness | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts","ggplot2","cowplot")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else if(.Platform$OS.type=="windows") utils::choose.files(caption="Select original Excel workbook",multi=FALSE,filters=matrix(c("Excel (*.xlsx)","*.xlsx","Excel (*.xls)","*.xls"),ncol=2,byrow=TRUE)) else file.choose()
}
if(length(DATA_FILE)!=1L || !file.exists(DATA_FILE) || !tolower(tools::file_ext(DATA_FILE)) %in% c("xlsx","xls")) stop("Select the original Excel workbook.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure_S3_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,POC=71L,MAOC=72L,DOC=73L,MBC=79L,MBP=82L,Va=84L,Sa=85L,Vl=86L,Pc=87L,Sl=88L,Vk=89L,Fe=90L,Sk=91L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u6837\u54C1\u4E2DDOC\u542B\u91CF(mg/kg)","MBC\u542B\u91CF(mg/kg)","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","\u9999\u8349\u9178","\u4E01\u9999\u9178","\u9999\u8349\u919B","\u5BF9\u9999\u8C46\u9178","\u4E01\u9999\u919B","\u9999\u8349\u916E","\u963F\u9B4F\u9178","\u4E01\u9999\u916E","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- c("Longitude","Latitude","AI","NPP","POC","MAOC","MBC","MBP","DOC")
lignin <- c("Va","Sa","Vl","Pc","Sl","Vk","Fe","Sk")
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,c("AI","NPP","POC","MAOC","MBC","MBP","DOC")])<0))stop("Unexpected negative measurements.")
d$Location <- factor(d$Location)
d$Lignin <- rowSums(d[,lignin],na.rm=FALSE) # Sigma8; no substitution of non-detects with zero
z <- function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness <- z(-d$AI); d$Lon <- z(d$Longitude); d$Lat <- z(d$Latitude)
for(k in c("NPP","POC","MAOC","MBC","MBP","DOC"))d[[paste0("Z_",k)]]<-z(d[[k]])
d$BG_EMF <- rowMeans(d[,c("Z_POC","Z_MAOC","Z_MBC","Z_MBP")])
# Matched subset for direct comparison of DOC and the plant-derived lignin pool.
a <- droplevels(d[is.finite(d$Lignin),,drop=FALSE]);a$Z_Lignin<-z(a$Lignin)
cat("Common plots:",nrow(d),"; Locations:",nlevels(d$Location),"; complete lignin:",nrow(a),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"
# S3a: NPP-lignin partial association, same Dryness and spatial adjustment as Fig. 3b.
mA <- fit(paste0("Z_Lignin ~ Z_NPP + Dryness",space),a)
sa <- coefrow(mA,"Z_NPP","NPP_lignin")
xx <- seq(min(a$Z_NPP),max(a$Z_NPP),length.out=150)
nd <- data.frame(Z_NPP=xx,Dryness=0,Lon=0,Lat=0)
pa_fit <- cbind(x=xx,contrast(mA,X(mA,nd)))
nd <- data.frame(Z_NPP=a$Z_NPP,Dryness=0,Lon=0,Lat=0)
a$adjusted <- as.numeric(residuals(mA))+contrast(mA,X(mA,nd))$fit
# S3b/c: EXACT same SWC-complete plots in both models, fixed original Z scores.
w <- droplevels(d[is.finite(d$SWC),,drop=FALSE]); w$Z_SWC <- z(w$SWC)
if(nrow(w)<20 || nlevels(w$Location)<3) stop("Insufficient SWC-complete sample.")
adj <- c("Without SWC"="","With SWC"=" + Z_SWC")
pair <- function(y,k){do.call(rbind,lapply(names(adj),function(j){m<-fit(paste0(y," ~ ",k," + Dryness",adj[[j]],space),w);cbind(adjustment=j,coefrow(m,k,paste(y,k,j,sep="_")))}))}
sb <- pair("Z_DOC","Z_NPP")
responses <- c("POC","MAOC","MBC","MBP")
sc <- do.call(rbind,lapply(responses,function(y)cbind(response=y,pair(paste0("Z_",y),"Z_DOC"))))
sc$q <- ave(sc$p,sc$adjustment,FUN=function(p)p.adjust(p,"BH"))
# S3d: reproduce sequential H1 models on full and lignin-complete samples;
# add Sigma8 only in the matched sample. All coefficients are Dryness effects.
forms <- c("BG_EMF ~ Dryness","BG_EMF ~ Dryness + Z_NPP","BG_EMF ~ Dryness + Z_NPP + Z_DOC","BG_EMF ~ Dryness + Z_NPP + Z_DOC + Z_Lignin")
labels <- c("Baseline","+ NPP","+ DOC","+ Lignin")
seqfit <- function(dat,which_models,lab){do.call(rbind,lapply(which_models,function(i)cbind(sample=lab,step=labels[i],coefrow(fit(paste0(forms[i],space),dat),"Dryness",paste(lab,i)) )))}
sdtab <- rbind(seqfit(d,1:3,"Full H1 sample"),seqfit(a,1:4,"Lignin-complete"))
for(nm in c("sa","sb","sc","sdtab")) utils::write.csv(get(nm),file.path(OUT,paste0("S3_",nm,"_coefficients.csv")),row.names=FALSE)
utils::write.csv(data.frame(Location=d$Location,Plot=d$Plot,SWC_complete=is.finite(d$SWC),Lignin_complete=is.finite(d$Lignin),Dryness=d$Dryness),file.path(OUT,"S3_sample_membership.csv"),row.names=FALSE)
# Visual design; construct grobs under ragg, not default PDF / Windows device.
suppressPackageStartupMessages({library(ggplot2);library(cowplot)})
if(.Platform$OS.type=="windows") grDevices::windowsFonts(Times=grDevices::windowsFont("TT Times New Roman"))
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {warning("Times New Roman unavailable; using serif.");FONT<-"serif"}
ink<-"#354B5A";teal<-"#20868A";gold<-"#C18A43";strip<-"#E8EEF0"
base<-theme_classic(base_size=8.8,base_family=FONT)+theme(text=element_text(colour="#202020"),axis.title=element_text(size=9.2),axis.text=element_text(size=8.2,colour="#202020"),axis.line=element_line(linewidth=.42),axis.ticks=element_line(linewidth=.36),axis.ticks.length=grid::unit(1.1,"mm"),plot.margin=margin(2,5,1,3),legend.title=element_blank(),legend.text=element_text(size=7.3),legend.key.width=grid::unit(6,"mm"),legend.margin=margin(0,0,0,0))
zero<-geom_vline(xintercept=0,linetype="dashed",colour="#999999",linewidth=.4)
fx<-expression("Standardized coefficient ("*beta*")")
fd<-expression("Dryness coefficient ("*beta*")")
pstr<-function(p)if(p<.001) "P < 0.001" else sprintf("P = %.3f",p)
pa<-ggplot(a,aes(Z_NPP,adjusted))+geom_ribbon(data=pa_fit,aes(x=x,ymin=lo,ymax=hi),inherit.aes=FALSE,fill=gold,alpha=.17)+geom_point(shape=21,fill=gold,colour="white",stroke=.24,size=1.95,alpha=.86)+geom_line(data=pa_fit,aes(x=x,y=fit),inherit.aes=FALSE,colour=gold,linewidth=.85,linetype=if(sa$p<.05)1 else 2)+labs(x="NPP (standardized)",y=expression(Sigma[8]*" lignin (adjusted z)"),subtitle=pstr(sa$p))+base+theme(plot.subtitle=element_text(size=8.2))
adjcols<-c("Without SWC"=ink,"With SWC"=teal)
sb$adjustment<-factor(sb$adjustment,levels=rev(names(adj)))
pb<-ggplot(sb,aes(beta,adjustment,colour=adjustment))+zero+geom_segment(aes(x=lo,xend=hi,yend=adjustment),linewidth=.65)+geom_point(shape=21,aes(fill=adjustment),size=2.4,stroke=.28,colour="white")+scale_colour_manual(values=adjcols)+scale_fill_manual(values=adjcols)+labs(x=fx,y=NULL,subtitle="NPP\u2013DOC association")+base+theme(legend.position="none",axis.ticks.y=element_blank(),axis.line.y=element_blank(),plot.subtitle=element_text(size=8.2))
sc$yy<-match(sc$response,rev(responses))+ifelse(sc$adjustment=="Without SWC",.13,-.13)
pc<-ggplot(sc,aes(beta,yy,colour=adjustment))+zero+geom_segment(aes(x=lo,xend=hi,yend=yy),linewidth=.59)+geom_point(aes(fill=adjustment),shape=21,size=2.1,stroke=.28,colour="white")+scale_colour_manual(values=adjcols)+scale_fill_manual(values=adjcols)+scale_y_continuous(breaks=1:4,labels=rev(responses),limits=c(.5,4.5))+labs(x=fx,y=NULL)+base+theme(axis.ticks.y=element_blank(),axis.line.y=element_blank(),legend.position="bottom",legend.direction="horizontal")+guides(fill="none")
sdtab$yy<-match(sdtab$step,rev(labels))+ifelse(sdtab$sample=="Full H1 sample",.13,-.13)
scols<-c("Full H1 sample"=ink,"Lignin-complete"=gold)
pd<-ggplot(sdtab,aes(beta,yy,colour=sample))+zero+geom_segment(aes(x=lo,xend=hi,yend=yy),linewidth=.59)+geom_point(aes(fill=sample),shape=21,size=2.1,stroke=.28,colour="white")+scale_colour_manual(values=scols)+scale_fill_manual(values=scols)+scale_y_continuous(breaks=1:4,labels=rev(labels),limits=c(.5,4.5))+labs(x=fd,y=NULL)+base+theme(axis.ticks.y=element_blank(),axis.line.y=element_blank(),legend.position="bottom",legend.direction="horizontal")+guides(fill="none")
panel<-function(p,letter,title)ggdraw()+draw_plot(p,x=.035,y=0,width=.965,height=.905)+draw_grob(grid::rectGrob(gp=grid::gpar(fill=strip,col=NA)),x=.09,y=.925,width=.88,height=.07)+draw_label(title,x=.53,y=.96,fontfamily=FONT,fontface="bold",size=9.0)+draw_label(letter,x=.012,y=.96,hjust=0,fontfamily=FONT,fontface="bold",size=13)
build<-function(){scratch<-tempfile(fileext=".png");ragg::agg_png(scratch,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit({grDevices::dev.off(dev);unlink(scratch)},add=TRUE);ggplotGrob(plot_grid(panel(pa,"a","Plant\u2013lignin coupling"),panel(pb,"b","Water-adjusted coupling"),panel(pc,"c","Water-adjusted C associations"),panel(pd,"d","Matched-sample sensitivity"),ncol=2))}
grob<-build()
save_one<-function(kind,path){if(kind=="pdf")grDevices::cairo_pdf(path,width=WIDTH,height=HEIGHT,family=FONT,bg="white",onefile=TRUE)else if(kind=="tiff")ragg::agg_tiff(path,width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white")else ragg::agg_png(path,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit(grDevices::dev.off(dev),add=TRUE);grid::grid.newpage();grid::grid.draw(grob)}
save_one("png",file.path(OUT,"Figure_S3_preview.png"));save_one("tiff",file.path(OUT,"Figure_S3_1200dpi.tiff"))
if(capabilities("cairo"))tryCatch(save_one("pdf",file.path(OUT,"Figure_S3.pdf")),error=function(e)warning("PDF failed; raster files retained: ",conditionMessage(e)))
writeLines(c(paste("Full H1 sample:",nrow(d),"; SWC-complete:",nrow(w),"; lignin-complete:",nrow(a)),"N.D. treated as missing, not zero. Sigma8 is a standing lignin phenol pool, not a carbon input flux.","All models use ML random Location intercept plus standardized lon/lat. Wald 95% CI and nominal normal-approximation P; c BH adjusted separately within each model specification.","Shared predictor and response standardization fixed on full H1 sample; Sigma8 and SWC standardized in their available subsets.","b/c use identical SWC-complete rows within each paired comparison; d uses full and nested lignin-complete sets; not independent groups. No causal mediation inferred."),file.path(OUT,"S3_notes.txt"),useBytes=TRUE)
message("Completed: ",OUT," | H1 plots: ",nrow(d)," | SWC: ",nrow(w)," | lignin: ",nrow(a))
if(.Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(file.path(OUT,"Figure_S3_preview.png"))),error=function(e)NULL)
})

})

# ==================== FigureS4 ====================
run_figure("FigureS4", {
# Figure S4 | H2 robustness | functional specificity in panel d
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
set.seed(20261205)
message("Figure S4 | Nutrient accessibility | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts","ggplot2","cowplot")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else if(.Platform$OS.type=="windows") utils::choose.files(caption="Select original Excel workbook",multi=FALSE,filters=matrix(c("Excel (*.xlsx)","*.xlsx","Excel (*.xls)","*.xls"),ncol=2,byrow=TRUE)) else file.choose()
}
if(length(DATA_FILE)!=1L || !file.exists(DATA_FILE) || !tolower(tools::file_ext(DATA_FILE)) %in% c("xlsx","xls")) stop("Workbook not found.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure_S4_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,TN=64L,TP=66L,DIP=69L,POC=71L,MAOC=72L,NO2=76L,MBC=79L,NO3=80L,NH4=81L,MBP=82L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u5168\u6C2E%","\u5168\u78F7\u542B\u91CFg/kg","\u6EB6\u89E3\u6027\u65E0\u673A\u78F7\u542B\u91CFmg/kg","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u4E9A\u785D\u6C2E\u542B\u91CFmg/kg","MBC\u542B\u91CF(mg/kg)","\u785D\u6001\u6C2E\u542B\u91CFmg/kg","\u94F5\u6001\u6C2E\u542B\u91CFmg/kg","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- measures
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,setdiff(measures,c("Longitude","Latitude"))])<0))stop("Unexpected negative measurements.")
d$Location <- factor(d$Location)
# DIN sums the three measured inorganic N concentrations (mg/kg as N, as labelled).
# No ratios with TN: the workbook includes zero TN values.
d$DIN <- d$NO2+d$NO3+d$NH4
z <- function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness <- z(-d$AI); d$Lon <- z(d$Longitude); d$Lat <- z(d$Latitude)
for(k in c("SWC","DIN","DIP","TN","TP","NPP","POC","MAOC","MBC","MBP"))d[[paste0("Z_",k)]]<-z(d[[k]])
# Same equal-dimension EMF definition as Figure 2; no DIN, DIP or SWC in response.
d$EMF <- (d$Z_NPP + (d$Z_POC+d$Z_MAOC)/2 + (d$Z_MBC+d$Z_MBP)/2)/3
cat("Common plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"
suppressPackageStartupMessages({library(ggplot2);library(cowplot)})
if(.Platform$OS.type=="windows") grDevices::windowsFonts(Times=grDevices::windowsFont("TT Times New Roman"))
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {warning("Times New Roman unavailable; using serif.");FONT<-"serif"}
ink<-"#354B5A";teal<-"#20868A";gold<-"#C18A43";strip<-"#E8EEF0"
base<-theme_classic(base_size=8.8,base_family=FONT)+theme(text=element_text(colour="#202020"),axis.title=element_text(size=9.2),axis.text=element_text(size=8.2,colour="#202020"),axis.line=element_line(linewidth=.42),axis.ticks=element_line(linewidth=.36),axis.ticks.length=grid::unit(1.1,"mm"),plot.margin=margin(2,5,1,3),legend.title=element_blank(),legend.text=element_text(size=7.3),legend.key.width=grid::unit(6,"mm"),legend.margin=margin(0,0,0,0))
zero<-geom_vline(xintercept=0,linetype="dashed",colour="#999999",linewidth=.4)
fx<-expression("Standardized coefficient ("*beta*")")
fd<-expression("Dryness coefficient ("*beta*")")
pstr<-function(p)if(p<.001) "P < 0.001" else sprintf("P = %.3f",p)

blue<-"#4077A4"; gray<-"#87949A"
forest<-function(a,xlab,cols=NULL){
  a$label<-factor(a$label,levels=rev(unique(as.character(a$label))))
  g<-ggplot(a,aes(beta,label))+zero+geom_segment(aes(x=lo,xend=hi,yend=label,colour=group),linewidth=.60,na.rm=TRUE)+geom_point(aes(fill=group),shape=21,colour="white",stroke=.28,size=2.2,na.rm=TRUE)+labs(x=xlab,y=NULL)+base+theme(axis.ticks.y=element_blank(),axis.line.y=element_blank(),legend.position="none")
  if(!is.null(cols))g<-g+scale_colour_manual(values=cols)+scale_fill_manual(values=cols)
  g
}
write_table<-function(x,n)utils::write.csv(x,file.path(OUT,n),row.names=FALSE,fileEncoding="UTF-8")

# a: exact Johnson Neyman roots for the Figure 4 total EMF model.
f <- function(y)paste0(y," ~ Z_SWC * Z_DIP + Z_DIN + Dryness",space)
term<-"Z_SWC:Z_DIP"
m<-fit(f("EMF"),d)
b<-lme4::fixef(m)[c("Z_DIP",term)]; V<-as.matrix(vcov(m))[names(b),names(b)]
crit<-qnorm(.975); wlim<-range(d$Z_SWC)
co<-c(b[1]^2-crit^2*V[1,1],2*(b[1]*b[2]-crit^2*V[1,2]),b[2]^2-crit^2*V[2,2])
while(length(co)>1 && abs(tail(co,1))<1e-12*max(1,abs(co)))co<-head(co,-1)
r<-if(length(co)>1)polyroot(co)else complex(0)
r<-sort(unique(Re(r[abs(Im(r))<1e-7])));r<-r[r>wlim[1]&r<wlim[2]]
slope<-function(w){M<-cbind(1,w); est<-drop(M%*%b); se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(w=w,fit=est,lo=est-crit*se,hi=est+crit*se)}
a<-slope(sort(unique(c(seq(wlim[1],wlim[2],length.out=400),r))))
ends<-c(wlim[1],r,wlim[2]);mid<-slope((head(ends,-1)+tail(ends,-1))/2)
jnt<-data.frame(from=head(ends,-1),to=tail(ends,-1),status=ifelse(mid$lo>0,"Positive",ifelse(mid$hi<0,"Negative","Not significant")))
jnt$SWC_from<-mean(d$SWC)+sd(d$SWC)*jnt$from;jnt$SWC_to<-mean(d$SWC)+sd(d$SWC)*jnt$to
write_table(jnt,"S4a_JN_intervals.csv");write_table(a,"S4a_conditional_slopes.csv")
pa<-ggplot(a,aes(w,fit))+geom_hline(yintercept=0,linetype=2,colour=gray,linewidth=.4)+geom_ribbon(aes(ymin=lo,ymax=hi),fill=gold,alpha=.19)+geom_line(colour=gold,linewidth=.85)+geom_vline(xintercept=r,linetype=3,colour=gray,linewidth=.4)+geom_rug(data=d,aes(x=Z_SWC),inherit.aes=FALSE,sides="b",alpha=.35,length=grid::unit(.025,"npc"))+labs(x="SWC (standardized)",y=expression("DIP\u2013EMF slope ("*beta*")"),subtitle=pstr(coefrow(m,term,"EMF")$p))+base+theme(plot.subtitle=element_text(size=8))
# b: same rows, same component z-scores, alternative response definitions.
funcs<-c("POC","MAOC","MBC","MBP")
d$Equal5<-rowMeans(d[,paste0("Z_",c("NPP",funcs))]);d$BG_EMF<-rowMeans(d[,paste0("Z_",funcs)])
d$SoilC<-rowMeans(d[,c("Z_POC","Z_MAOC")]);d$Microbial<-rowMeans(d[,c("Z_MBC","Z_MBP")])
resp<-c(EMF="3 dimensions",Equal5="5 indicators",BG_EMF="Belowground",SoilC="Soil C",Microbial="Microbial")
btab<-do.call(rbind,lapply(names(resp),function(k)coefrow(fit(f(k),d),term,resp[[k]])))
btab$q<-p.adjust(btab$p,"BH");btab$label<-btab$model;btab$group<-ifelse(btab$model=="3 dimensions","Main","Alternative")
write_table(btab,"S4b_response_sensitivity.csv")
pb<-forest(btab,expression("SWC \u00D7 DIP ("*beta*")"),c(Main=gold,Alternative=ink))
# c: maximize valid BG-EMF sample WITHOUT screening on NPP, TN or TP.
# Keep means and SDs from the main H2 sample; compare exactly the same BG response.
need<-c("Longitude","Latitude","AI","SWC","DIP","NO2","NO3","NH4",funcs)
maxd<-plots[complete.cases(plots[,need]),,drop=FALSE]
maxd$Location<-factor(maxd$Location);maxd$DIN<-maxd$NO2+maxd$NO3+maxd$NH4
refz<-function(x,k)(x-mean(d[[k]]))/sd(d[[k]])
maxd$Dryness<--refz(maxd$AI,"AI");maxd$Lon<-refz(maxd$Longitude,"Longitude");maxd$Lat<-refz(maxd$Latitude,"Latitude")
for(k in c("SWC","DIN","DIP",funcs))maxd[[paste0("Z_",k)]]<-refz(maxd[[k]],k)
maxd$BG_EMF<-rowMeans(maxd[,paste0("Z_",funcs)])
stopifnot(all(d$Plot %in% maxd$Plot))
ctab<-rbind(coefrow(fit(f("BG_EMF"),d),term,"Common sample"),coefrow(fit(f("BG_EMF"),maxd),term,"Maximum available"))
ctab$label<-ctab$model;ctab$group<-c("Common","Maximum")
write_table(ctab,"S4c_maximum_sample.csv");write_table(data.frame(Plot=maxd$Plot,Location=maxd$Location,Common=maxd$Plot%in%d$Plot),"S4c_sample_membership.csv")
pc<-forest(ctab,expression("SWC \u00D7 DIP ("*beta*")"),c(Common=ink,Maximum=teal))+labs(subtitle="Same belowground response")+theme(plot.subtitle=element_text(size=8))
# d: component-specific SWC x DIP interactions, common sample and model.
# Each response uses exactly the component z score already used in EMF.
# Wald intervals are pointwise; BH adjustment covers the five component tests.
components <- c("NPP","POC","MAOC","MBC","MBP")
dtab <- do.call(rbind,lapply(components,function(k)
  coefrow(fit(f(paste0("Z_",k)),d),term,k)))
stopifnot(all(dtab$n==nrow(d)),all(is.finite(dtab$beta)),all(is.finite(dtab$p)))
dtab$q <- p.adjust(dtab$p,method="BH")
dtab$label <- factor(dtab$model,levels=rev(components))
dtab$group <- c("Plant","Soil carbon","Soil carbon","Microbial","Microbial")
dtab$significance <- ifelse(dtab$q<.05,"BH q < 0.05","BH q >= 0.05")
write_table(dtab,"S4d_function_specific_interactions.csv")
component_cols <- c(Plant="#20868A","Soil carbon"="#C18A43",Microbial="#4077A4")
pd <- ggplot(dtab,aes(x=beta,y=label))+zero+
  geom_segment(aes(x=lo,xend=hi,yend=label,colour=group),linewidth=.65,lineend="round")+
  geom_point(aes(colour=group,fill=ifelse(q<.05,group,"Not significant")),
    shape=21,stroke=.65,size=2.4)+
  scale_colour_manual(values=component_cols,guide="none")+
  scale_fill_manual(values=c(component_cols,"Not significant"="white"),guide="none")+
  scale_x_continuous(breaks=scales::breaks_pretty(n=4),expand=expansion(mult=.09))+
  labs(x=expression("SWC \u00D7 DIP ("*beta*")"),y=NULL,subtitle="Filled: BH-adjusted q < 0.05")+
  base+theme(axis.ticks.y=element_blank(),axis.line.y=element_blank(),
             legend.position="none",plot.subtitle=element_text(size=8))
# Keep the original spatial sensitivity analysis as a supplementary table only.
# Full-sample scaling and model are unchanged when a Location is omitted.
safe <- function(dd,label) {
  tryCatch(coefrow(fit(f("EMF"),dd),term,label),error=function(e){
    warning("Leave-one-Location-out fit failed for ",label,": ",conditionMessage(e))
    data.frame(model=label,term=term,beta=NA_real_,lo=NA_real_,hi=NA_real_,
               p=NA_real_,singular=NA,n=nrow(dd))
  })
}
loo_tab <- rbind(safe(d,"Full model"),do.call(rbind,lapply(levels(d$Location),function(g)
  safe(droplevels(d[d$Location!=g,,drop=FALSE]),g))))
loo_tab$Location_ID <- c("Full",sprintf("L%02d",seq_len(nlevels(d$Location))))
loo_tab$delta_from_full <- loo_tab$beta-loo_tab$beta[1L]
write_table(loo_tab,"Table_S4_leave_one_Location_out.csv")
panel<-function(p,letter,title)ggdraw()+draw_plot(p,x=.035,y=0,width=.965,height=.905)+draw_grob(grid::rectGrob(gp=grid::gpar(fill=strip,col=NA)),x=.09,y=.925,width=.88,height=.07)+draw_label(title,x=.53,y=.96,fontfamily=FONT,fontface="bold",size=9.0)+draw_label(letter,x=.012,y=.96,hjust=0,fontfamily=FONT,fontface="bold",size=13)
build<-function(){scratch<-tempfile(fileext=".png");ragg::agg_png(scratch,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit({grDevices::dev.off(dev);unlink(scratch)},add=TRUE);ggplotGrob(plot_grid(panel(pa,"a","Phosphorus significance region"),panel(pb,"b","Index sensitivity"),panel(pc,"c","Sample-size sensitivity"),panel(pd,"d","Function-specific responses"),ncol=2))}
grob<-build()
save_one<-function(kind,path){if(kind=="pdf")grDevices::cairo_pdf(path,width=WIDTH,height=HEIGHT,family=FONT,bg="white",onefile=TRUE)else if(kind=="tiff")ragg::agg_tiff(path,width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white")else ragg::agg_png(path,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit(grDevices::dev.off(dev),add=TRUE);grid::grid.newpage();grid::grid.draw(grob)}
save_one("png",file.path(OUT,"Figure_S4_preview.png"));save_one("tiff",file.path(OUT,"Figure_S4_1200dpi.tiff"))
if(capabilities("cairo"))tryCatch(save_one("pdf",file.path(OUT,"Figure_S4.pdf")),error=function(e)warning("PDF failed; raster files retained: ",conditionMessage(e)))

writeLines(c("a: exact Johnson\u2013Neyman roots, pointwise normal-Wald intervals, observed SWC only; no simultaneous confidence band.","b: same common sample and component z scores; nominal Wald intervals, BH q values in CSV.","c: BG-EMF = mean of four belowground z scores. Maximum available plots are not selected on NPP, TN or TP; all scaling fixed to Figure 4 common sample.","d: five standardized component responses fitted on the same common sample with the same SWC x DIP model. Filled points denote BH q < 0.05 over five tests; horizontal intervals are nominal 95% Wald intervals. Component-specific significance is not a direct test of differences among component slopes. Leave-one-Location-out results are retained separately in Table_S4_leave_one_Location_out.csv; failed fits flagged.","No causal phosphorus limitation inferred."),file.path(OUT,"S4_notes.txt"),useBytes=TRUE)
message("Completed: ",OUT)
if(.Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(file.path(OUT,"Figure_S4_preview.png"))),error=function(e)NULL)
})

})

# ==================== FigureS5 ====================
run_figure("FigureS5", {
# Figure S5 | Microbial functional strategy shifts (H3)
# Exact workbook-specific edition; 2026-12-05. No sheet/column menus.
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
YAS_NAME <- basename(YAS_DATA_FILE)
YAS_FILE <- YAS_DATA_FILE # optional full path; if not found, select this exact workbook
YAS_SHEET <- "YAS_Necromass_74sites"
YAS_ID <- "Plot"
YAS_COL <- c(Y="Y_TPM_sum", A="A_TPM_sum", S="S_TPM_sum")
set.seed(20261205)
message("Figure S5 | Exact YAS workbook | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts","ggplot2","cowplot")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else if(.Platform$OS.type=="windows") utils::choose.files(caption="Select original Excel workbook",multi=FALSE,filters=matrix(c("Excel (*.xlsx)","*.xlsx","Excel (*.xls)","*.xls"),ncol=2,byrow=TRUE)) else file.choose()
}
if(length(DATA_FILE)!=1L || !file.exists(DATA_FILE) || !tolower(tools::file_ext(DATA_FILE)) %in% c("xlsx","xls")) stop("Workbook not found.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure_S5_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,TN=64L,TP=66L,DIP=69L,POC=71L,MAOC=72L,DOC=73L,NO2=76L,MBC=79L,NO3=80L,NH4=81L,MBP=82L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u5168\u6C2E%","\u5168\u78F7\u542B\u91CFg/kg","\u6EB6\u89E3\u6027\u65E0\u673A\u78F7\u542B\u91CFmg/kg","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u6837\u54C1\u4E2DDOC\u542B\u91CF(mg/kg)","\u4E9A\u785D\u6C2E\u542B\u91CFmg/kg","MBC\u542B\u91CF(mg/kg)","\u785D\u6001\u6C2E\u542B\u91CFmg/kg","\u94F5\u6001\u6C2E\u542B\u91CFmg/kg","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- measures
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,setdiff(measures,c("Longitude","Latitude"))])<0))stop("Unexpected negative measurements.")
# Exact plot-level YAS workbook; do not choose a sheet from the plant-soil table.
if(!nzchar(YAS_FILE)){
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desks <- unique(c(dirname(DATA_FILE),file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desks,YAS_NAME)
  hit <- candidates[file.exists(candidates)]
  YAS_FILE <- if(length(hit)) hit[1] else {message("Select: ",YAS_NAME);file.choose()}
}
if(length(YAS_FILE)!=1L || !file.exists(YAS_FILE) || !tolower(tools::file_ext(YAS_FILE)) %in% c("xlsx","xls"))stop("YAS workbook not found.")
if(identical(normalizePath(YAS_FILE),normalizePath(DATA_FILE)))stop("Select the separate 74-site YAS workbook, not the plant-soil workbook.")
if(!YAS_SHEET %in% readxl::excel_sheets(YAS_FILE))stop("Incorrect YAS workbook: required sheet YAS_Necromass_74sites is absent. Select the uploaded (2).xlsx file.")
yas <- as.data.frame(readxl::read_excel(YAS_FILE,sheet=YAS_SHEET,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
needed <- c(YAS_ID,unname(YAS_COL),"P_cycling")
if(!all(needed %in% names(yas)))stop("YAS columns missing: ",paste(setdiff(needed,names(yas)),collapse=", "))
key <- function(x)toupper(trimws(as.character(x)))
y <- data.frame(ID=key(yas[[YAS_ID]]),Y=num(yas[[YAS_COL[["Y"]]]],"Y"),A=num(yas[[YAS_COL[["A"]]]],"A"),S=num(yas[[YAS_COL[["S"]]]],"S"),Pcycle=num(yas[["P_cycling"]],"P_cycling"),stringsAsFactors=FALSE)
y <- y[!is.na(y$ID)&nzchar(y$ID),,drop=FALSE]
message("YAS workbook: ",basename(YAS_FILE)," | sheet: ",YAS_SHEET," | unique rows: ",nrow(y))
if(anyDuplicated(y$ID))stop("Duplicate YAS plot IDs: resolve sequencing repeats before analysis; no automatic aggregation.")
if(anyDuplicated(key(d$Plot)))stop("Number Plot is not unique across Locations; use a verified matching key.")
if(any(as.matrix(y[,c("Y","A","S")])<0,na.rm=TRUE))stop("Negative TPM values.")
m<-match(key(d$Plot),y$ID); d$Y<-y$Y[m];d$A<-y$A[m];d$S<-y$S[m];d$Pcycle<-y$Pcycle[m]
valid<-complete.cases(d[,c("Y","A","S","Pcycle")]) & d$Y>0 & d$A>0 & d$S>0 & d$Pcycle>0
utils::write.csv(d[!valid,c("Location","Plot","Y","A","S","Pcycle")],file.path(OUT,"YAS_unmatched_or_nonpositive.csv"),row.names=FALSE)
d<-d[valid,,drop=FALSE]
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient matched positive YAS plots. Check IDs, TPM and sample matching.")
d$Location<-factor(d$Location)
d$DIN<-d$NO2+d$NO3+d$NH4
z<-function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness<-z(-d$AI);d$Lon<-z(d$Longitude);d$Lat<-z(d$Latitude)
for(k in c("SWC","DIN","DIP","NPP","DOC","POC","MAOC","MBC","MBP"))d[[paste0("Z_",k)]]<-z(d[[k]])

# Same common sample for all main panels. Log TPM is relative gene abundance,
# not absolute abundance, measured allocation, or realized physiological rates.
d$logY<-log(d$Y); d$logA<-log(d$A); d$logS<-log(d$S); d$logP<-log(d$Pcycle)
for(k in c("Y","A","S","P")) d[[paste0("Zlog",k)]]<-z(d[[paste0("log",k)]])
# Orthonormal log-ratio basis for the three positive YAS TPM components.
# B1 > 0: S and A jointly enriched relative to Y.
# B2 > 0: S enriched relative to A. Orthogonal basis does NOT guarantee
# empirical uncorrelatedness. Both are included jointly and checked for VIF.
d$B1raw<-sqrt(2/3)*((d$logS+d$logA)/2-d$logY)
d$B2raw<-(d$logS-d$logA)/sqrt(2)
d$B1<-z(d$B1raw); d$B2<-z(d$B2raw)
d$SY<-z(d$logS-d$logY); d$AY<-z(d$logA-d$logY)
funcs<-c("POC","MAOC","MBC","MBP")
d$BG_EMF<-rowMeans(d[,paste0("Z_",funcs)])
write_out<-function(x,name)utils::write.csv(x,file.path(OUT,name),row.names=FALSE,fileEncoding="UTF-8")
write_out(d,"Figure5_matched_plots.csv")
cat("Matched plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"

suppressPackageStartupMessages({library(ggplot2);library(cowplot)})
if(.Platform$OS.type=="windows") grDevices::windowsFonts(Times=grDevices::windowsFont("TT Times New Roman"))
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {warning("Times New Roman unavailable; using serif.");FONT<-"serif"}
ink<-"#354B5A";teal<-"#20868A";gold<-"#C18A43";strip<-"#E8EEF0"
base<-theme_classic(base_size=8.8,base_family=FONT)+theme(text=element_text(colour="#202020"),axis.title=element_text(size=9.2),axis.text=element_text(size=8.2,colour="#202020"),axis.line=element_line(linewidth=.42),axis.ticks=element_line(linewidth=.36),axis.ticks.length=grid::unit(1.1,"mm"),plot.margin=margin(2,5,1,3),legend.title=element_blank(),legend.text=element_text(size=7.3),legend.key.width=grid::unit(6,"mm"),legend.margin=margin(0,0,0,0))
zero<-geom_vline(xintercept=0,linetype="dashed",colour="#999999",linewidth=.4)
fx<-expression("Standardized coefficient ("*beta*")")
fd<-expression("Dryness coefficient ("*beta*")")
pstr<-function(p)if(p<.001) "P < 0.001" else sprintf("P = %.3f",p)

blue<-"#4077A4"; gray<-"#87949A"
forest<-function(a,xlab,cols=NULL){
  a$label<-factor(a$label,levels=rev(unique(as.character(a$label))))
  g<-ggplot(a,aes(beta,label))+zero+geom_segment(aes(x=lo,xend=hi,yend=label,colour=group),linewidth=.60,na.rm=TRUE)+geom_point(aes(fill=group),shape=21,colour="white",stroke=.28,size=2.2,na.rm=TRUE)+labs(x=xlab,y=NULL)+base+theme(axis.ticks.y=element_blank(),axis.line.y=element_blank(),legend.position="none")
  if(!is.null(cols))g<-g+scale_colour_manual(values=cols)+scale_fill_manual(values=cols)
  g
}
write_table<-function(x,n)utils::write.csv(x,file.path(OUT,n),row.names=FALSE,fileEncoding="UTF-8")

NBOOT<-499L
locs<-levels(d$Location)
boot_data<-function(){pick<-sample(locs,length(locs),replace=TRUE);dd<-do.call(rbind,lapply(seq_along(pick),function(j){a<-d[d$Location==pick[j],,drop=FALSE];a$Location<-paste0("boot",j);a}));dd$Location<-factor(dd$Location);dd}
boot_ci<-function(M,point){do.call(rbind,lapply(names(point),function(k){x<-M[,k];x<-x[is.finite(x)];ci<-if(length(x)>=.8*NBOOT)quantile(x,c(.025,.975),names=FALSE)else c(NA_real_,NA_real_);data.frame(label=k,beta=unname(point[k]),lo=ci[1],hi=ci[2],successful=length(x),attempted=NBOOT)}))}

# a: raw standardized log TPM observations plus adjusted fixed-effect slopes.
ks<-c("Y","A","S"); pal<-c(Y=teal,A=gold,S=blue)
fs<-setNames(paste0("Zlog",ks," ~ Dryness",space),ks)
mods<-lapply(fs,fit,dat=d)
obs<-do.call(rbind,lapply(ks,function(k)data.frame(strategy=k,Dryness=d$Dryness,TPM=d[[paste0("Zlog",k)]])))
xx<-seq(min(d$Dryness),max(d$Dryness),length.out=100)
curves<-do.call(rbind,lapply(ks,function(k){nd<-data.frame(Dryness=xx,Lon=0,Lat=0);cbind(strategy=k,Dryness=xx,contrast(mods[[k]],X(mods[[k]],nd)))}))
atab<-do.call(rbind,lapply(ks,function(k)coefrow(mods[[k]],"Dryness",k)));atab$q<-p.adjust(atab$p,"BH")
write_table(atab,"S5a_strategy_slopes.csv");write_table(curves,"S5a_adjusted_curves.csv")
pa<-ggplot(obs,aes(Dryness,TPM,colour=strategy))+geom_point(size=1.15,alpha=.45)+geom_line(data=curves,aes(y=fit),linewidth=.85)+scale_colour_manual(values=pal)+labs(x="Dryness (standardized)",y="Log TPM (standardized)")+base+theme(legend.position="bottom",legend.direction="horizontal")
# b: paired differences of the EXACT separate standardized slopes in Fig 5a.
# Cluster bootstrap preserves within-plot and within-Location correlations.
getdiff<-function(bs)c("Y - A"=bs[["Y"]]-bs[["A"]],"Y - S"=bs[["Y"]]-bs[["S"]],"S - A"=bs[["S"]]-bs[["A"]])
getsl<-function(dd)vapply(fs,function(f0)unname(lme4::fixef(fit(f0,dd))["Dryness"]),numeric(1))
pt<-getdiff(vapply(mods,function(m)unname(lme4::fixef(m)["Dryness"]),numeric(1)))
set.seed(20261205); B<-matrix(NA_real_,NBOOT,length(pt),dimnames=list(NULL,names(pt)))
for(i in seq_len(NBOOT)){B[i,]<-tryCatch(getdiff(getsl(boot_data())),error=function(e)rep(NA_real_,length(pt)));if(i%%100==0)message("S5 bootstrap: ",i,"/",NBOOT)}
btab<-boot_ci(B,pt);btab$group<-"Difference";write_table(btab,"S5b_paired_slope_differences.csv");write_table(as.data.frame(B),"S5b_bootstrap_draws.csv")
pb<-forest(btab,expression("Slope difference ("*Delta*beta*")"),c(Difference=ink))+labs(subtitle="Paired Location bootstrap, 95% CI")+theme(plot.subtitle=element_text(size=7.5))
# c: empirical dependence among four strategy coordinates.
vv<-c("SY","AY","B1","B2"); rr<-cor(d[,vv],method="spearman")
ctab<-expand.grid(x=seq_along(vv),y=seq_along(vv));ctab$r<-rr[cbind(ctab$x,ctab$y)];ctab<-ctab[ctab$y>ctab$x,]
write_table(cbind(variable=rownames(rr),as.data.frame(rr)),"S5c_strategy_correlations.csv")
pc<-ggplot(ctab,aes(x,y,fill=r))+geom_tile(colour="white",linewidth=.4)+geom_text(aes(label=sprintf("%.2f",r),colour=abs(r)>.65),size=3,family=FONT)+scale_colour_manual(values=c("TRUE"="white","FALSE"=ink),guide="none")+scale_fill_gradient2(low=blue,mid="white",high="#BD4A37",limits=c(-1,1),name=expression(rho),guide=guide_colourbar(barwidth=grid::unit(22,"mm"),barheight=grid::unit(2,"mm")))+scale_x_continuous(breaks=1:4,labels=c("S/Y","A/Y","B1","B2"),limits=c(.5,4.5),expand=c(0,0))+scale_y_reverse(breaks=1:4,labels=c("S/Y","A/Y","B1","B2"),limits=c(4.5,.5),expand=c(0,0))+coord_fixed()+base+labs(x=NULL,y=NULL)+theme(axis.line=element_blank(),axis.ticks=element_blank(),legend.position="bottom")
# d: compare environmental baseline with 1-ratio and 2-coordinate models.
# The two joint bases span identical columns, so report their equality in the table,
# not as redundant plotted evidence. Positive AICc gain favours an addition.
aicc<-function(m){k<-attr(logLik(m),"df");n<-nobs(m);if(n<=k+1)return(NA_real_);AIC(m)+2*k*(k+1)/(n-k-1)}
add<-c("S/Y only"="SY","A/Y only"="AY","Joint ILR"="B1 + B2","Joint log ratios"="SY + AY")
dtab<-do.call(rbind,lapply(funcs,function(k){basef<-paste0("Z_",k," ~ Dryness + Z_SWC + Z_DIN + Z_DIP");m0<-fit(paste0(basef,space),d);do.call(rbind,lapply(names(add),function(j){m1<-fit(paste0(basef," + ",add[[j]],space),d);LR<-max(0,2*as.numeric(logLik(m1)-logLik(m0)));df<-attr(logLik(m1),"df")-attr(logLik(m0),"df");data.frame(response=k,strategy=j,gain=aicc(m0)-aicc(m1),LR=LR,df=df,p=pchisq(LR,df,lower.tail=FALSE),singular=lme4::isSingular(m1))}))}))
dtab$q<-p.adjust(dtab$p,"BH");write_table(dtab,"S5d_strategy_representation.csv")
show<-dtab[dtab$strategy!="Joint log ratios",];show$strategy<-factor(show$strategy,levels=names(add)[1:3]);show$response<-factor(show$response,levels=rev(funcs));show$yy<-as.numeric(show$response)+c(-.19,0,.19)[as.numeric(show$strategy)]
pd<-ggplot(show,aes(gain,yy,colour=strategy))+zero+geom_point(size=1.9)+scale_colour_manual(values=c("S/Y only"=blue,"A/Y only"=gold,"Joint ILR"=ink))+scale_y_continuous(breaks=1:4,labels=rev(funcs))+labs(x="AICc gain over baseline",y=NULL)+base+theme(axis.ticks.y=element_blank(),axis.line.y=element_blank(),legend.position="bottom",legend.direction="horizontal")
panel<-function(p,letter,title)ggdraw()+draw_plot(p,x=.035,y=0,width=.965,height=.905)+draw_grob(grid::rectGrob(gp=grid::gpar(fill=strip,col=NA)),x=.09,y=.925,width=.88,height=.07)+draw_label(title,x=.53,y=.96,fontfamily=FONT,fontface="bold",size=9.0)+draw_label(letter,x=.012,y=.96,hjust=0,fontfamily=FONT,fontface="bold",size=13)
build<-function(){scratch<-tempfile(fileext=".png");ragg::agg_png(scratch,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit({grDevices::dev.off(dev);unlink(scratch)},add=TRUE);ggplotGrob(plot_grid(panel(pa,"a","Strategy trajectories"),panel(pb,"b","Direct slope contrasts"),panel(pc,"c","Strategy dependence"),panel(pd,"d","Representation sensitivity"),ncol=2))}
grob<-build()
save_one<-function(kind,path){if(kind=="pdf")grDevices::cairo_pdf(path,width=WIDTH,height=HEIGHT,family=FONT,bg="white",onefile=TRUE)else if(kind=="tiff")ragg::agg_tiff(path,width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white")else ragg::agg_png(path,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit(grDevices::dev.off(dev),add=TRUE);grid::grid.newpage();grid::grid.draw(grob)}
save_one("png",file.path(OUT,"Figure_S5_preview.png"));save_one("tiff",file.path(OUT,"Figure_S5_1200dpi.tiff"))
if(capabilities("cairo"))tryCatch(save_one("pdf",file.path(OUT,"Figure_S5.pdf")),error=function(e)warning("PDF failed; raster files retained: ",conditionMessage(e)))

writeLines(c("a: observed standardized log TPM points and population fixed-effect curves at mean longitude and latitude. TPM denotes relative gene-set potential.","b: paired Location bootstrap of the original separate-model slope differences, fixed original scaling. Percentile 95% CIs if at least 80% successful; few Locations limit inference. Intervals are not multiplicity-adjusted.","c: Spearman correlation of standardized log ratios and ILR balances; orthogonal basis does not ensure empirical independence.","d: same environmental baseline and plots, compare AICc gains; two joint representations span the same predictor space and should be equivalent up to numerical tolerance. Only one is plotted.","No actual allocation, activity, growth or causality inferred."),file.path(OUT,"S5_notes.txt"),useBytes=TRUE)
message("Completed: ",OUT)
if(.Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(file.path(OUT,"Figure_S5_preview.png"))),error=function(e)NULL)
})

})

# ==================== FigureS6 ====================
run_figure("FigureS6", {
# Figure S6 | Comparative evidence for three resource-constraint hypotheses
# Exact workbook-specific edition; 2026-12-05. No sheet/column menus.
# Windows R GUI. Source the entire UTF-8 script. All plots use observed data.
# No RStudio required. Outputs: 1200 dpi TIFF, one-page PDF, PNG, model table.
local({
DATA_NAME <- basename(MAIN_DATA_FILE)
DATA_FILE <- MAIN_DATA_FILE # optional full path, using forward slashes
WIDTH <- 6.2; HEIGHT <- 5.1; DPI <- 1200
FONT <- "Times New Roman"
YAS_NAME <- basename(YAS_DATA_FILE)
YAS_FILE <- YAS_DATA_FILE # optional full path; if not found, select this exact workbook
YAS_SHEET <- "YAS_Necromass_74sites"
YAS_ID <- "Plot"
YAS_COL <- c(Y="Y_TPM_sum", A="A_TPM_sum", S="S_TPM_sum")
set.seed(20261205)
message("Figure S6 | Three competing hypotheses | Windows R GUI")
packages <- c("readxl","lme4","ragg","systemfonts","ggplot2","cowplot")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(any(!vapply(packages,requireNamespace,logical(1),quietly=TRUE))) stop("Required package installation failed.")
if(!nzchar(DATA_FILE)) {
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desktops <- unique(c(file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desktops,DATA_NAME); hit <- candidates[file.exists(candidates)]
  DATA_FILE <- if(length(hit)) hit[1] else if(.Platform$OS.type=="windows") utils::choose.files(caption="Select original Excel workbook",multi=FALSE,filters=matrix(c("Excel (*.xlsx)","*.xlsx","Excel (*.xls)","*.xls"),ncol=2,byrow=TRUE)) else file.choose()
}
if(length(DATA_FILE)!=1L || !file.exists(DATA_FILE) || !tolower(tools::file_ext(DATA_FILE)) %in% c("xlsx","xls")) stop("Workbook not found.")
OUT <- file.path(dirname(DATA_FILE),paste0("Figure_S6_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(!dir.create(OUT,recursive=TRUE,showWarnings=FALSE) && !dir.exists(OUT)) stop("Cannot create output folder.")
# 1. Workbook-specific import: row 2 headers, row 3 onwards data.
raw <- as.data.frame(readxl::read_excel(DATA_FILE,sheet="Sheet1",range=readxl::cell_limits(c(2L,1L),c(NA,116L)),col_names=FALSE,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
idx <- c(Location=1L,Plot=7L,Longitude=15L,Latitude=16L,SWC=21L,NPP=45L,TN=64L,TP=66L,DIP=69L,POC=71L,MAOC=72L,DOC=73L,NO2=76L,MBC=79L,NO3=80L,NH4=81L,MBP=82L,AI=114L)
expected <- c("Location","Number Plot","lon","lat","SWC","NPP","\u5168\u6C2E%","\u5168\u78F7\u542B\u91CFg/kg","\u6EB6\u89E3\u6027\u65E0\u673A\u78F7\u542B\u91CFmg/kg","\u9897\u7C92\u6709\u673A\u78B3\u542B\u91CFg/kg","\u77FF\u7269\u7ED3\u5408\u6001\u6709\u673A\u78B3\u542B\u91CFg/kg","\u6837\u54C1\u4E2DDOC\u542B\u91CF(mg/kg)","\u4E9A\u785D\u6C2E\u542B\u91CFmg/kg","MBC\u542B\u91CF(mg/kg)","\u785D\u6001\u6C2E\u542B\u91CFmg/kg","\u94F5\u6001\u6C2E\u542B\u91CFmg/kg","\u5FAE\u751F\u7269\u91CF\u78F7(MBP)\u542B\u91CFmg/kg","AI")
h <- trimws(as.character(unlist(raw[1,],use.names=FALSE)))
if(!identical(unname(h[idx]),expected)) { print(data.frame(column=idx,expected=expected,actual=h[idx]));stop("Workbook header mismatch.") }
raw <- raw[-1,,drop=FALSE]
clean <- function(x){s<-trimws(as.character(x));s[tolower(s)%in%c("","na","nan","n/a","#n/a","null","/","-","--","\u2014","\u7F3A\u5931","\u65E0\u6570\u636E","n.d.","n.d","nd")]<-NA_character_;s}
num <- function(x,k){s<-clean(x);v<-suppressWarnings(as.numeric(s));bad<-!is.na(s)&!is.finite(v);if(any(bad))stop("Invalid numeric values in ",k," (Excel rows ",paste(which(bad)+2L,collapse=", "),")");v}
rows <- data.frame(Location=clean(raw[[1]]),Plot=clean(raw[[7]]),stringsAsFactors=FALSE)
measures <- setdiff(names(idx),c("Location","Plot"))
for(k in measures) rows[[k]] <- num(raw[[idx[k]]],k)
blank <- is.na(rows$Location)&is.na(rows$Plot)&rowSums(!is.na(rows[,measures]))==0
rows <- rows[!blank,,drop=FALSE]
if(anyNA(rows$Location)||anyNA(rows$Plot)) stop("Missing plot or Location ID.")
# Collapse repeated species records. Never count species rows as soil replicates.
# Conflicts in required variables exclude that plot; optional variables with conflicts become NA.
required <- measures
groups <- split(seq_len(nrow(rows)),interaction(rows$Location,rows$Plot,drop=TRUE,lex.order=TRUE))
plots <- do.call(rbind,lapply(groups,function(ii){
  a <- rows[ii,,drop=FALSE]; v <- lapply(a[,measures,drop=FALSE],function(x)unique(x[!is.na(x)]))
  out <- data.frame(Location=a$Location[1],Plot=a$Plot[1],stringsAsFactors=FALSE)
  for(k in measures)out[[k]]<-if(length(v[[k]])==1) v[[k]][1] else NA_real_
  out$Conflict<-paste(names(v)[lengths(v)>1],collapse="; ");out
}))
rownames(plots)<-NULL
ok <- complete.cases(plots[,required]); d <- plots[ok,,drop=FALSE]
utils::write.csv(plots[!ok | nzchar(plots$Conflict),],file.path(OUT,"Plot_QC.csv"),row.names=FALSE,fileEncoding="UTF-8")
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient complete plots/Locations.")
if(any(as.matrix(d[,setdiff(measures,c("Longitude","Latitude"))])<0))stop("Unexpected negative measurements.")
# Exact plot-level YAS workbook; do not choose a sheet from the plant-soil table.
if(!nzchar(YAS_FILE)){
  roots <- unique(c(path.expand("~"),Sys.getenv(c("USERPROFILE","OneDrive","OneDriveConsumer","OneDriveCommercial"))))
  roots <- roots[nzchar(roots)]
  desks <- unique(c(dirname(DATA_FILE),file.path(roots,"Desktop"),file.path(roots,"\u684C\u9762"),file.path(roots,"OneDrive","Desktop"),file.path(roots,"OneDrive","\u684C\u9762")))
  candidates <- file.path(desks,YAS_NAME)
  hit <- candidates[file.exists(candidates)]
  YAS_FILE <- if(length(hit)) hit[1] else {message("Select: ",YAS_NAME);file.choose()}
}
if(length(YAS_FILE)!=1L || !file.exists(YAS_FILE) || !tolower(tools::file_ext(YAS_FILE)) %in% c("xlsx","xls"))stop("YAS workbook not found.")
if(identical(normalizePath(YAS_FILE),normalizePath(DATA_FILE)))stop("Select the separate 74-site YAS workbook, not the plant-soil workbook.")
if(!YAS_SHEET %in% readxl::excel_sheets(YAS_FILE))stop("Incorrect YAS workbook: required sheet YAS_Necromass_74sites is absent. Select the uploaded (2).xlsx file.")
yas <- as.data.frame(readxl::read_excel(YAS_FILE,sheet=YAS_SHEET,col_types="text",.name_repair="unique_quiet"),stringsAsFactors=FALSE)
needed <- c(YAS_ID,unname(YAS_COL),"P_cycling")
if(!all(needed %in% names(yas)))stop("YAS columns missing: ",paste(setdiff(needed,names(yas)),collapse=", "))
key <- function(x)toupper(trimws(as.character(x)))
y <- data.frame(ID=key(yas[[YAS_ID]]),Y=num(yas[[YAS_COL[["Y"]]]],"Y"),A=num(yas[[YAS_COL[["A"]]]],"A"),S=num(yas[[YAS_COL[["S"]]]],"S"),Pcycle=num(yas[["P_cycling"]],"P_cycling"),stringsAsFactors=FALSE)
y <- y[!is.na(y$ID)&nzchar(y$ID),,drop=FALSE]
message("YAS workbook: ",basename(YAS_FILE)," | sheet: ",YAS_SHEET," | unique rows: ",nrow(y))
if(anyDuplicated(y$ID))stop("Duplicate YAS plot IDs: resolve sequencing repeats before analysis; no automatic aggregation.")
if(anyDuplicated(key(d$Plot)))stop("Number Plot is not unique across Locations; use a verified matching key.")
if(any(as.matrix(y[,c("Y","A","S")])<0,na.rm=TRUE))stop("Negative TPM values.")
m<-match(key(d$Plot),y$ID); d$Y<-y$Y[m];d$A<-y$A[m];d$S<-y$S[m];d$Pcycle<-y$Pcycle[m]
valid<-complete.cases(d[,c("Y","A","S","Pcycle")]) & d$Y>0 & d$A>0 & d$S>0 & d$Pcycle>0
utils::write.csv(d[!valid,c("Location","Plot","Y","A","S","Pcycle")],file.path(OUT,"YAS_unmatched_or_nonpositive.csv"),row.names=FALSE)
d<-d[valid,,drop=FALSE]
if(nrow(d)<20||length(unique(d$Location))<3)stop("Insufficient matched positive YAS plots. Check IDs, TPM and sample matching.")
d$Location<-factor(d$Location)
d$DIN<-d$NO2+d$NO3+d$NH4
z<-function(x){if(!is.finite(sd(x))||sd(x)==0)stop("Zero or invalid variance.");as.numeric(scale(x))}
d$Dryness<-z(-d$AI);d$Lon<-z(d$Longitude);d$Lat<-z(d$Latitude)
for(k in c("SWC","DIN","DIP","NPP","DOC","POC","MAOC","MBC","MBP"))d[[paste0("Z_",k)]]<-z(d[[k]])

# Same common sample for all main panels. Log TPM is relative gene abundance,
# not absolute abundance, measured allocation, or realized physiological rates.
d$logY<-log(d$Y); d$logA<-log(d$A); d$logS<-log(d$S); d$logP<-log(d$Pcycle)
for(k in c("Y","A","S","P")) d[[paste0("Zlog",k)]]<-z(d[[paste0("log",k)]])
# Orthonormal log-ratio basis for the three positive YAS TPM components.
# B1 > 0: S and A jointly enriched relative to Y.
# B2 > 0: S enriched relative to A. Orthogonal basis does NOT guarantee
# empirical uncorrelatedness. Both are included jointly and checked for VIF.
d$B1raw<-sqrt(2/3)*((d$logS+d$logA)/2-d$logY)
d$B2raw<-(d$logS-d$logA)/sqrt(2)
d$B1<-z(d$B1raw); d$B2<-z(d$B2raw)
d$SY<-z(d$logS-d$logY); d$AY<-z(d$logA-d$logY)
funcs<-c("POC","MAOC","MBC","MBP")
d$BG_EMF<-rowMeans(d[,paste0("Z_",funcs)])
write_out<-function(x,name)utils::write.csv(x,file.path(OUT,name),row.names=FALSE,fileEncoding="UTF-8")
write_out(d,"Figure6_matched_plots.csv")
cat("Matched plots:",nrow(d),"; Locations:",nlevels(d$Location),"\n")
# 2. Models. Same spatial adjustment and random Location intercept as Figure 2.
# ML is used consistently. Singular fits are retained and flagged, not silently switched.
ctrl <- lme4::lmerControl(optimizer="bobyqa",optCtrl=list(maxfun=30000),check.conv.singular="ignore")
fit <- function(f,dat){m<-lme4::lmer(as.formula(f),data=dat,REML=FALSE,control=ctrl);if(any(!is.finite(lme4::fixef(m)))||anyNA(lme4::fixef(m,add.dropped=TRUE)))stop("Invalid model coefficients.");m}
# Predict population-level adjusted means and contrasts; fixed-effect Wald intervals.
X <- function(m,nd){b<-lme4::fixef(m);mm<-model.matrix(delete.response(terms(lme4::nobars(formula(m)))),nd);if(!all(names(b)%in%colnames(mm)))stop("Model matrix mismatch.");mm[,names(b),drop=FALSE]}
contrast <- function(m,M){b<-lme4::fixef(m);V<-as.matrix(vcov(m));y<-as.numeric(M%*%b);se<-sqrt(pmax(0,rowSums((M%*%V)*M)));data.frame(fit=y,lo=y-1.96*se,hi=y+1.96*se)}
coefrow <- function(m,k,label){b<-lme4::fixef(m)[k];se<-sqrt(diag(as.matrix(vcov(m))))[k];data.frame(model=label,term=k,beta=unname(b),lo=unname(b-1.96*se),hi=unname(b+1.96*se),p=unname(2*pnorm(-abs(b/se))),singular=lme4::isSingular(m),n=nobs(m))}
space <- " + Lon + Lat + (1|Location)"


# 3. All eight combinations, same response, rows and spatial controls.
# H1 and H3 are proxy modules, not measured causal mechanisms. H2 includes
# the moisture x P interaction motivated by Fig. 4, so this is a follow-up
# comparison, not independent confirmation on new observations.
modules <- list(H1=c("Z_NPP","Z_DOC"),
                H2=c("Z_SWC","Z_DIN","Z_DIP","Z_SWC:Z_DIP"),
                H3=c("B1","B2","ZlogP"))
sets <- list(Base=character(0), H1="H1", H2="H2", H3="H3",
             H12=c("H1","H2"), H13=c("H1","H3"),
             H23=c("H2","H3"), Full=c("H1","H2","H3"))
forms <- vapply(sets,function(k)paste0("BG_EMF ~ ",paste(c("Dryness",unlist(modules[k],use.names=FALSE)),collapse=" + "),space),character(1))
# Avoid anova.merMod calls on different data expressions. No likelihood
# comparisons are required for the figure. Keep covariance estimates flagged.
mods <- lapply(forms,fit,dat=d)
if(any(vapply(mods,nobs,numeric(1))!=nrow(d)))stop("Models do not have identical samples.")
model_tab <- do.call(rbind,lapply(names(mods),function(k){m<-mods[[k]];ll<-logLik(m);np<-attr(ll,"df");nn<-nobs(m);aa<-AIC(m);data.frame(model=k,n=nn,k=np,AIC=aa,AICc=if(nn>np+1)aa+2*np*(np+1)/(nn-np-1)else NA_real_,singular=lme4::isSingular(m))}))
write_out(model_tab,"Model_diagnostics.csv")

# a. Conditional GLS commonality: hold the residual covariance fixed at the
# full mixed-model estimate for all 2^3 combinations. R(S) is the fraction
# of BASELINE weighted residual SS removed by adding S. This is NOT the
# usual marginal/conditional mixed-model R2. Shared fractions may be negative
# (suppression); do not truncate or interpret as causal contributions.
commonality <- function(dat,model_full){
  vloc<-as.numeric(lme4::VarCorr(model_full)$Location[1,1]); ve<-sigma(model_full)^2
  if(!is.finite(ve)||ve<=0||!is.finite(vloc)||vloc<0)stop("Invalid covariance estimate")
  V<-diag(ve,nrow(dat))+vloc*outer(as.character(dat$Location),as.character(dat$Location),FUN="==")
  L<-t(chol(V)); yw<-forwardsolve(L,dat$BG_EMF)
  sse<-vapply(forms,function(f){mm<-model.matrix(lme4::nobars(as.formula(f)),dat);xw<-forwardsolve(L,mm);m<-lm.fit(xw,yw);if(m$rank<ncol(mm))stop("Rank-deficient GLS design");sum(m$residuals^2)},numeric(1))
  if(sse["Base"]<=0)stop("Invalid baseline residual SS")
  rr<-1-sse/sse["Base"]
  u1<-rr[["Full"]]-rr[["H23"]];u2<-rr[["Full"]]-rr[["H13"]];u3<-rr[["Full"]]-rr[["H12"]]
  shared12<-rr[["H13"]]+rr[["H23"]]-rr[["H3"]]-rr[["Full"]]
  shared13<-rr[["H12"]]+rr[["H23"]]-rr[["H2"]]-rr[["Full"]]
  shared23<-rr[["H12"]]+rr[["H13"]]-rr[["H1"]]-rr[["Full"]]
  shared123<-rr[["H1"]]+rr[["H2"]]+rr[["H3"]]-rr[["H12"]]-rr[["H13"]]-rr[["H23"]]+rr[["Full"]]
  parts<-c(H1=u1,H2=u2,H3=u3,H12=shared12,H13=shared13,H23=shared23,H123=shared123)
  stopifnot(abs(sum(parts)-rr[["Full"]])<1e-7)
  list(r=rr,parts=parts,main=c(H1=u1,H2=u2,H3=u3,Shared=sum(parts[4:7])),full=rr[["Full"]])
}
ca <- commonality(d,mods$Full)
write_out(data.frame(module=names(ca$parts),fraction=unname(ca$parts)),"a_commonality_all_fractions.csv")
write_out(data.frame(model=names(ca$r),conditional_R2=unname(ca$r)),"a_common_covariance_R2.csv")

suppressPackageStartupMessages({library(ggplot2);library(cowplot)})
if(.Platform$OS.type=="windows") grDevices::windowsFonts(Times=grDevices::windowsFont("TT Times New Roman"))
if(!any(tolower(systemfonts::system_fonts()$family)==tolower(FONT))) {warning("Times New Roman unavailable; using serif.");FONT<-"serif"}
ink<-"#354B5A";teal<-"#20868A";gold<-"#C18A43";strip<-"#E8EEF0"
base<-theme_classic(base_size=8.8,base_family=FONT)+theme(text=element_text(colour="#202020"),axis.title=element_text(size=9.2),axis.text=element_text(size=8.2,colour="#202020"),axis.line=element_line(linewidth=.42),axis.ticks=element_line(linewidth=.36),axis.ticks.length=grid::unit(1.1,"mm"),plot.margin=margin(2,5,1,3),legend.title=element_blank(),legend.text=element_text(size=7.3),legend.key.width=grid::unit(6,"mm"),legend.margin=margin(0,0,0,0))
zero<-geom_vline(xintercept=0,linetype="dashed",colour="#999999",linewidth=.4)
fx<-expression("Standardized coefficient ("*beta*")")
fd<-expression("Dryness coefficient ("*beta*")")
pstr<-function(p)if(p<.001) "P < 0.001" else sprintf("P = %.3f",p)

blue<-"#4077A4"; gray<-"#87949A"
forest<-function(a,xlab,cols=NULL){
  a$label<-factor(a$label,levels=rev(unique(as.character(a$label))))
  g<-ggplot(a,aes(beta,label))+zero+geom_segment(aes(x=lo,xend=hi,yend=label,colour=group),linewidth=.60,na.rm=TRUE)+geom_point(aes(fill=group),shape=21,colour="white",stroke=.28,size=2.2,na.rm=TRUE)+labs(x=xlab,y=NULL)+base+theme(axis.ticks.y=element_blank(),axis.line.y=element_blank(),legend.position="none")
  if(!is.null(cols))g<-g+scale_colour_manual(values=cols)+scale_fill_manual(values=cols)
  g
}
write_table<-function(x,n)utils::write.csv(x,file.path(OUT,n),row.names=FALSE,fileEncoding="UTF-8")

NBOOT<-499L
locs<-levels(d$Location)
boot_data<-function(){pick<-sample(locs,length(locs),replace=TRUE);dd<-do.call(rbind,lapply(seq_along(pick),function(j){a<-d[d$Location==pick[j],,drop=FALSE];a$Location<-paste0("boot",j);a}));dd$Location<-factor(dd$Location);dd}
boot_ci<-function(M,point){do.call(rbind,lapply(names(point),function(k){x<-M[,k];x<-x[is.finite(x)];ci<-if(length(x)>=.8*NBOOT)quantile(x,c(.025,.975),names=FALSE)else c(NA_real_,NA_real_);data.frame(label=k,beta=unname(point[k]),lo=ci[1],hi=ci[2],successful=length(x),attempted=NBOOT)}))}

# a/b: exactly the GLS commonality of Fig 6; paired draws preserve comparison.
# c: signed change in Dryness coefficient, not a causal mediated fraction.
main_names<-c("Base","H1","H2","H3","Full")
get_change<-function(mm){v<-vapply(mm[main_names],function(m)unname(lme4::fixef(m)["Dryness"]),numeric(1));setNames(v[-1]-v[1],paste0("Change_",main_names[-1]))}
stat<-function(a,mm)c(a$main, H2_minus_H1=a$main[["H2"]]-a$main[["H1"]], H2_minus_H3=a$main[["H2"]]-a$main[["H3"]],get_change(mm))
point<-stat(ca,mods)
set.seed(20261205);B<-matrix(NA_real_,NBOOT,length(point),dimnames=list(NULL,names(point)))
# Keep valid commonality draws even when one of the attenuation fits fails.
for(i in seq_len(NBOOT)){
 dd<-boot_data()
 mf<-tryCatch(fit(forms[["Full"]],dd),error=function(e)NULL)
 if(!is.null(mf)){
  aa<-tryCatch(commonality(dd,mf),error=function(e)NULL)
  if(!is.null(aa))B[i,1:6]<-c(aa$main,aa$main[["H2"]]-aa$main[["H1"]],aa$main[["H2"]]-aa$main[["H3"]])
  mm<-lapply(forms[main_names[-length(main_names)]],function(f0)tryCatch(fit(f0,dd),error=function(e)NULL));mm$Full<-mf
  for(k in main_names[-1])if(!is.null(mm$Base)&&!is.null(mm[[k]]))B[i,paste0("Change_",k)]<-unname(lme4::fixef(mm[[k]])["Dryness"]-lme4::fixef(mm$Base)["Dryness"])
 }
 if(i%%100==0)message("S6 bootstrap: ",i,"/",NBOOT)
}
ci<-boot_ci(B,point);write_table(ci,"S6_bootstrap_intervals.csv");write_table(as.data.frame(B),"S6_bootstrap_draws.csv")
# Plot point estimates even if too few bootstrap draws for intervals.
pal<-c(H1=teal,H2=gold,H3=blue,Shared=gray,Full=ink)
atab<-ci[match(c("H1","H2","H3","Shared"),ci$label),];atab$group<-atab$label
pa<-forest(atab,"Unique / shared fraction",pal)+scale_x_continuous(labels=scales::label_percent(accuracy=1))
btab<-ci[match(c("H2_minus_H1","H2_minus_H3"),ci$label),];btab$label<-c("H2 \u2212 H1","H2 \u2212 H3");btab$group<-"H2"
pb<-forest(btab,"Difference in unique fraction",pal)+scale_x_continuous(labels=scales::label_percent(accuracy=1))
ctab<-ci[match(paste0("Change_",main_names[-1]),ci$label),];ctab$label<-main_names[-1];ctab$group<-ctab$label
pc<-forest(ctab,expression("Change in dryness "*beta),pal)+labs(subtitle="Added module minus baseline")+theme(plot.subtitle=element_text(size=8))
# d: complexity-aware drop-one comparison on the same rows, ML AICc.
# Positive reduced-minus-full AICc favours retaining the respective module.
aicc<-function(m){k<-attr(logLik(m),"df");n<-nobs(m);if(n<=k+1)return(NA_real_);AIC(m)+2*k*(k+1)/(n-k-1)}
red<-c(H1="H23",H2="H13",H3="H12")
dtab<-data.frame(label=names(red),group=names(red),gain=vapply(red,function(k)aicc(mods[[k]])-aicc(mods$Full),numeric(1)))
dtab$AICc_reduced<-vapply(red,function(k)aicc(mods[[k]]),numeric(1));dtab$AICc_full<-aicc(mods$Full)
write_table(dtab,"S6d_drop_one_AICc.csv")
dtab$label<-factor(dtab$label,levels=rev(names(red)))
pd<-ggplot(dtab,aes(gain,label,colour=group))+zero+geom_segment(aes(x=0,xend=gain,yend=label),linewidth=.65)+geom_point(shape=21,aes(fill=group),colour="white",stroke=.3,size=2.4)+scale_colour_manual(values=pal)+scale_fill_manual(values=pal)+labs(x=expression(Delta*"AICc (reduced \u2212 full)"),y=NULL,subtitle="Positive: retaining module favoured")+base+theme(legend.position="none",axis.ticks.y=element_blank(),axis.line.y=element_blank(),plot.subtitle=element_text(size=7.5))
panel<-function(p,letter,title)ggdraw()+draw_plot(p,x=.035,y=0,width=.965,height=.905)+draw_grob(grid::rectGrob(gp=grid::gpar(fill=strip,col=NA)),x=.09,y=.925,width=.88,height=.07)+draw_label(title,x=.53,y=.96,fontfamily=FONT,fontface="bold",size=9.0)+draw_label(letter,x=.012,y=.96,hjust=0,fontfamily=FONT,fontface="bold",size=13)
build<-function(){scratch<-tempfile(fileext=".png");ragg::agg_png(scratch,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit({grDevices::dev.off(dev);unlink(scratch)},add=TRUE);ggplotGrob(plot_grid(panel(pa,"a","Contribution uncertainty"),panel(pb,"b","Between-module contrasts"),panel(pc,"c","Dryness effect changes"),panel(pd,"d","Complexity-adjusted support"),ncol=2))}
grob<-build()
save_one<-function(kind,path){if(kind=="pdf")grDevices::cairo_pdf(path,width=WIDTH,height=HEIGHT,family=FONT,bg="white",onefile=TRUE)else if(kind=="tiff")ragg::agg_tiff(path,width=WIDTH,height=HEIGHT,units="in",res=DPI,compression="lzw",background="white")else ragg::agg_png(path,width=WIDTH,height=HEIGHT,units="in",res=300,background="white");dev<-grDevices::dev.cur();on.exit(grDevices::dev.off(dev),add=TRUE);grid::grid.newpage();grid::grid.draw(grob)}
save_one("png",file.path(OUT,"Figure_S6_preview.png"));save_one("tiff",file.path(OUT,"Figure_S6_1200dpi.tiff"))
if(capabilities("cairo"))tryCatch(save_one("pdf",file.path(OUT,"Figure_S6.pdf")),error=function(e)warning("PDF failed; raster files retained: ",conditionMessage(e)))

writeLines(c("a/b: GLS commonality uses the full-model covariance in each cluster resample; fractions refer to baseline weighted residual SS, not ordinary R2. Shared contributions may be negative.","c: signed coefficient changes use paired draws and fixed original scaling; not mediated percentages.","499 whole-Location resamples with replacement, duplicate groups relabelled. Percentile intervals shown only if at least 80% of draws succeed for each term. Few independent Locations limit inference.","d: ML AICc of each reduced model minus full model; same response and rows. Positive values favour retaining module. AICc uses plot count, conventional approximation for mixed models; not independent-location predictive validation.","Intervals are descriptive pointwise intervals; no causal attribution."),file.path(OUT,"S6_notes.txt"),useBytes=TRUE)
message("Completed: ",OUT)
if(.Platform$OS.type=="windows")tryCatch(shell.exec(normalizePath(file.path(OUT,"Figure_S6_preview.png"))),error=function(e)NULL)
})

})

# Summary of executed sections.
if (length(.run_results)) {
  status <- data.frame(figure=names(.run_results),
                       status=vapply(.run_results, function(x) if(x$ok) "OK" else "FAILED", character(1)),
                       detail=vapply(.run_results, function(x) x$detail, character(1)))
  print(status, row.names=FALSE)
  if (any(status$status == "FAILED")) warning("One or more figure sections failed. See status above.")
}
