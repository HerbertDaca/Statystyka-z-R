# Maintained, dependency-free alternatives to the original coursework scripts.
# All functions accept input data explicitly; no hard-coded user paths,
# package installation side effects, or external data downloads.

parse_decimal <- function(x) {
  text <- trimws(gsub(",", ".", as.character(x), fixed = TRUE))
  value <- suppressWarnings(as.numeric(text))
  invalid <- !is.na(x) & nzchar(text) & is.na(value)
  if (any(invalid)) warning(sum(invalid), " nonnumeric value(s) treated as NA")
  value
}

latest_year <- function(df) {
  stopifnot(is.data.frame(df), "Rok" %in% names(df), any(!is.na(df$Rok)))
  year <- max(df$Rok, na.rm = TRUE)
  df[!is.na(df$Rok) & df$Rok == year, , drop = FALSE]
}

employment_analysis <- function(df) {
  stopifnot(all(c("Rok","XA03","XA04","XA05") %in% names(df)))
  d <- latest_year(df)
  d$agriculture <- parse_decimal(d$XA03)
  d$industry <- parse_decimal(d$XA04)
  d$services <- parse_decimal(d$XA05)
  d$total <- d$agriculture + d$industry + d$services
  d$agriculture_share <- ifelse(d$total > 0, d$agriculture/d$total, NA_real_)
  d$industry_share <- ifelse(d$total > 0, d$industry/d$total, NA_real_)
  d$services_share <- ifelse(d$total > 0, d$services/d$total, NA_real_)
  selected <- d[which(d$agriculture_share >= .20), , drop = FALSE]
  selected <- head(selected[order(selected$agriculture_share), , drop = FALSE], 10)
  list(data = d, quantiles = quantile(d$total, probs=c(0,.01,.05,.1,.9,.95,.96,.97,.98,.99,1),
                                      na.rm=TRUE), selected = selected)
}

regional_childcare <- function(df) {
  stopifnot(all(c("Rok","Wojewodztwo","XB03") %in% names(df)))
  d <- latest_year(df)
  groups <- split(parse_decimal(d$XB03), d$Wojewodztwo)
  do.call(rbind, lapply(names(groups), function(region) {
    v <- groups[[region]]
    v <- v[is.finite(v)]
    q <- if (length(v)) quantile(v,c(.25,.5,.75),names=FALSE) else rep(NA_real_,3)
    data.frame(region=region,n=length(v),mean=if(length(v)) mean(v) else NA_real_,
               median=if(length(v)) median(v) else NA_real_,
               min=if(length(v)) min(v) else NA_real_, max=if(length(v)) max(v) else NA_real_,
               sd=sd(v),q25=q[1],q50=q[2],q75=q[3])
  }))
}

investment_per_capita <- function(df) {
  stopifnot(all(c("Rok","XA17","XA29") %in% names(df)))
  population <- parse_decimal(df$XA29)
  inv <- parse_decimal(df$XA17)
  # XA17 is in millions of PLN; retain original unit (million PLN / person).
  ratio <- ifelse(population > 0, inv / population, NA_real_)
  counts <- table(cut(ratio, breaks=seq(0,.05,.01),include.lowest=TRUE), df$Rok)
  list(counts=counts, proportion_by_year=prop.table(counts,2),
       outside_or_missing=sum(is.na(cut(ratio,breaks=seq(0,.05,.01),include.lowest=TRUE))))
}

center_matrix <- function(x) {
  stopifnot(is.matrix(x),is.numeric(x),nrow(x)>1L)
  sweep(x, 2, colMeans(x), FUN="-")
}

pca_analysis <- function(x) {
  stopifnot(is.matrix(x), is.numeric(x),nrow(x)>1L)
  centered <- center_matrix(x)
  model <- prcomp(centered, center=FALSE, scale.=FALSE)
  reconstruction <- model$rotation %*% diag(model$sdev^2,nrow=length(model$sdev)) %*% t(model$rotation)
  list(model=model, covariance=cov(x), reconstructed_covariance=reconstruction,
       explained_variance=model$sdev^2/sum(model$sdev^2))
}

weighted_outer_sum <- function(vectors, weights) {
  stopifnot(is.matrix(vectors), is.numeric(vectors),nrow(vectors)==length(weights))
  t(vectors) %*% (vectors * weights)
}
