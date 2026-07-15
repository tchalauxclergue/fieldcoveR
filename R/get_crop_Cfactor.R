

get.crop.Cfactor <- function(
    crop,
    dictionary.crop,
    dictionary.columns,
    ref.pheno.data,
    ref.pheno.columns  = c("Group", "Category", "Crop"),
    path.new.pheno,
    stage.start,
    stage.end,
    year,
    period.focus         = c("start", "end"),
    pheno.date.format    = "%d-%b",
    ref.SLR.data,
    SLR.columns        = c("Category", "Cultivation_type", "Previous_crop"),
    SLR.values,
    dt.erosivity,
    resolution         = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    aggregate.FUN      = mean,
    na.rp              = TRUE,
    round.digits       = 2,
    all.stages         = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages        = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    prep.stages        = c("F"),
    pheno.skip.fornat  = "n.r.",
    stage.end.duration = 1L,
    digits.rel         = 4,
    round.Cfac         = 2,
    verbose            = TRUE,
    save.dir,
    note
  ){



  # look for the type of crop in the field
  # extract information from the dictionary


  # IS THERE phonological data

  # if this crop exist in JKI data: get the crop code (WW = 202)

  # in the folder of JKI look for the files that correponding for starting and end stages (10 - 24) for this crop


}
