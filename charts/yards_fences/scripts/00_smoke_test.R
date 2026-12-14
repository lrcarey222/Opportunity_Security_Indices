# Smoke test: renders a tiny chart on both grounds with the yard palette (checks fonts, renderer, Edge PDF).
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
yf_figure("fig00")
d <- data.frame(yard = c("small", "medium", "large", "none"), n = c(3, 7, 12, 5))
d$yard <- factor(d$yard, levels = d$yard)
yf_render("fig00_smoke_test", "fig00", function() {
  ggplot(d, aes(yard, n, fill = yard)) + geom_col(width = 0.6) +
    geom_text(aes(label = YF_YARD_SHORT[as.character(yard)]), vjust = -0.4, family = FAM, colour = YF_INK[["primary"]], size = yf_pt(8)) +
    scale_fill_manual(values = YF_YARD, guide = "none") + yf_theme(family = FAM) + labs(x = NULL, y = NULL)
}, body_h = 2.4, title = "Smoke test: three yards palette", subtitle = "Not a publication chart",
notes = "Note: test only.", source = "Source: none.", data = d, meta = list(status = "test"))
