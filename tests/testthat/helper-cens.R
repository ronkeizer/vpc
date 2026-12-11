# dv of a vpcdb with censored values restored as -Inf (lloq) / Inf (uloq)
cens_dv <- function(db, what = c("obs", "sim")) {
  what <- match.arg(what)
  dv <- db[[what]]$dv
  cens <- db$cens[[what]]
  dv[cens %in% "lloq"] <- -Inf
  dv[cens %in% "uloq"] <- Inf
  dv
}
