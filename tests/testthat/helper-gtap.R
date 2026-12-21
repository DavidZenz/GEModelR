# Synthetic balanced economy. All goods have positive bilateral trade and
# positive production by every activity, including off-diagonal production.
gtapFixture = function(nRegions = 3L, nGoods = 4L) {
  stopifnot(nRegions >= 3, nGoods >= 4)
  goods = c("chm", "food", "sea", "air", if (nGoods > 4) paste0("g", 5:nGoods))
  regions = c("chn", "pol", "row", if (nRegions > 3) paste0("r", 4:nRegions))
  sets = list(reg = regions, comm = goods, acts = goods, marg = c("sea", "air"),
              endw = c("capital", "land", "mineral"),
              endwt = c("mobile", "sluggish", "fixed"))
  make = function(value, ...) {
    axes = c(...)
    labels = setNames(lapply(axes, function(axis) sets[[axis]]), axes)
    array(value, lengths(labels), labels)
  }
  industry = function(x) make(x, "comm", "acts", "reg")
  sector = function(x) make(x, "comm", "reg")
  activity = function(x) make(x, "acts", "reg")
  trade = function(x) make(x / nRegions, "comm", "reg", "reg")
  region = function(x) make(x, "reg")
  factorUse = make(20, "endw", "acts", "reg")
  output = industry(8 / nGoods + (goods %in% sets$marg))
  for (i in seq_len(nGoods)) output[i, i, ] = output[i, i, ] + 90
  flows = list(
    dver = 12, dpsm = region(1), evos = factorUse, evfb = factorUse,
    evfp = factorUse, maks = output, makb = output, save = region(10 * nGoods),
    vdep = region(2 * nGoods), vxsb = trade(48), vfob = trade(48),
    vcif = trade(50), vmsb = trade(50), vst = make(nGoods, "marg", "reg"),
    vtwr = make(1 / nRegions, "marg", "comm", "reg", "reg"),
    vkb = region(200 * nGoods)
  )
  for (prefix in c("vd", "vm")) for (suffix in c("b", "p")) {
    flows[[paste0(prefix, "f", suffix)]] = industry(20 / nGoods)
    for (use in c("g", "p", "i")) {
      flows[[paste0(prefix, use, suffix)]] = sector(if (use == "p") 18 else 6)
    }
  }
  parameters = list(
    eflg = make(diag(3), "endw", "endwt"), incp = sector(1),
    esbd = sector(2), esbt = activity(0.1), esbc = activity(0.3),
    esbv = activity(1), etrq = activity(-2), esbq = sector(0),
    subp = sector(0.7), esbg = region(1), esbm = sector(4),
    esbs = make(1, "marg"), etre = make(-1, "endw", "reg"),
    rflx = region(0.5), rdlt = 1L
  )
  list(gtapsets = sets, gtapdata = flows, gtapparm = parameters)
}

# One extra shipment from chn to pol costs 3 at basic prices, 3.5 FOB,
# 4 CIF and 5 after import duty. The third region supplies the freight.
# Scale the increments together to preserve the seven accounting identities.
gtapShipment = function(scale = 1, nRegions = 3L, nGoods = 4L) {
  db = gtapFixture(nRegions, nGoods)
  flows = db$gtapdata
  increase = function(fields, index, amount) {
    for (field in fields) {
      x = flows[[field]]
      x[index] = x[index] + scale * amount
      flows[[field]] <<- x
    }
  }
  cell = function(...) matrix(c(...), nrow = 1L)
  route = cell("chm", "chn", "pol")
  increase("vxsb", route, 3)
  increase("vfob", route, 3.5)
  increase("vcif", route, 4)
  increase("vmsb", route, 5)
  increase("vtwr", cell("sea", "chm", "chn", "pol"), 0.5)
  increase("vst", cell("sea", "row"), 0.5)
  increase(c("makb", "maks"), cell("sea", "sea", "row"), 0.5)
  increase(c("evos", "evfb", "evfp"), cell("capital", "sea", "row"), 0.5)
  increase("makb", cell("chm", "chm", "chn"), 3)
  increase("maks", cell("chm", "chm", "chn"), 2.6)
  increase("evos", cell("capital", "chm", "chn"), 2.4)
  increase("evfb", cell("capital", "chm", "chn"), 2.5)
  increase("evfp", cell("capital", "chm", "chn"), 2.6)
  increase("vmpb", cell("chm", "pol"), 5)
  increase("vmpp", cell("chm", "pol"), 5.25)
  increase("save", "chn", 3.5)
  increase("save", "pol", -4)
  increase("save", "row", 0.5)
  db$gtapdata = flows
  db
}

# Exercise the GTAP accounts, header mapping and shock coordinates without
# an external TABLO file. Only the tariff and quantity equation is synthetic.
gtapAccountingModel = function() {
  db = gtapFixture()
  sets = db$gtapsets[c("comm", "acts", "reg", "marg", "endw")]
  text = vapply(names(sets), function(name) {
    sprintf("Set %s (%s);", name, paste(sets[[name]], collapse = ","))
  }, character(1))
  aliases = c(makb = "makeb", maks = "makes", vtwr = "vtmfsd")
  for (header in setdiff(names(db$gtapdata), c("dver", "dpsm", "evos", "vkb"))) {
    field = if (header %in% names(aliases)) aliases[[header]] else header
    axes = names(dimnames(db$gtapdata[[header]]))
    indices = letters[8L + seq_along(axes)]
    domains = paste(sprintf("(all,%s,%s)", indices, axes), collapse = "")
    text = c(text,
      sprintf("Coefficient %s %s(%s);", domains, field, paste(indices, collapse = ",")),
      sprintf('Read %s from file gtapdata header "%s";', field, toupper(header)))
  }
  path = tempfile(fileext = ".tab")
  on.exit(unlink(path))
  writeLines(c(text,
    "Variable (all,c,comm)(all,r,reg)(all,s,reg) tms(c,r,s);",
    "Variable (all,c,comm)(all,r,reg)(all,s,reg) qxs(c,r,s);",
    "Equation trade (all,c,comm)(all,r,reg)(all,s,reg) qxs(c,r,s) = -tms(c,r,s);"
  ), path)
  model = GEModel$new()
  model$loadTablo(path)
  model$setClosure("tms")
  model
}
