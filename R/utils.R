# Utilities shared by the chapters of the book.
# Sourced from index.Rmd, so everything defined here is available in all chapters.

# Data retrieval -------------------------------------------------------------

read_html = function(url, which = integer(), header = T, trim = T) {
  readHTMLTable(rawToChar(GET(url)$content), which = which, header = header, trim = trim)
}

read_gsheet = function(file, sheet) {
  drive_get(file) %>% read_sheet(sheet = sheet)
}

read_fred = function(id, from, fq = "Monthly", fam = NULL) {
  read_csv(str_c("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id, "&cosd=", from, "&coed=", today(),
                 "&fq=", fq, if (is.null(fam)) "" else str_c("&fam=", fam),
                 "&vintage_date=", today(), "&revision_date=", today(), "&nd=", from),
           col_names = T)
}

# Downloads a World Bank indicator into <name>.zip and unzips it into <name>/.
download_worldbank = function(indicator, name) {
  tryCatch(
    {
      download.file(str_c("https://api.worldbank.org/v2/en/indicator/", indicator, "?downloadformat=csv"),
                    destfile = str_c(name, ".zip"), mode = "wb")
    },
    error = function(cond) {
      message(cond)
      return(NULL)
    })

  unzip(str_c(name, ".zip"), overwrite = T, exdir = name)
}

# Reads the indicator table of a World Bank archive downloaded by
# download_worldbank in long format.
read_worldbank = function(name, values_to) {
  csv = unzip(str_c(name, ".zip"), list = T) %>% pull(Name) %>% str_subset("^(?!Metadata)")

  read_csv(file.path(name, csv), skip = 4, col_names = T, trim_ws = T) %>%
    select(-c(`Country Code`, `Indicator Name`, `Indicator Code`)) %>%
    pivot_longer(-`Country Name`, names_to = "Year", values_to = values_to) %>%
    mutate(Year = as.numeric(Year))
}

# Reads a World Bank indicator for the given countries, ordered by the ranking
# of the countries and ready to be plotted against Year.
worldbank_indicator = function(name, values_to, countries, scale = 1, since = thisyear - 30) {
  read_worldbank(name, values_to) %>%
    mutate(`Country Name` = rename_worldbank_country(`Country Name`),
           across(all_of(values_to), ~. / scale)) %>%
    filter(!is.na(.data[[values_to]]) & Year >= since & `Country Name` %in% countries) %>%
    mutate(`Country Name` = factor(`Country Name`, levels = countries)) %>%
    rename(Country = "Country Name")
}

# Reads a monthly time series of a market ratio from multpl.com.
read_multpl = function(url, from) {
  read_html(url, which = 1, header = T) %>%
    rename(date = Date,
           price = "\n\nValue\n\n\n\nValue\n") %>%
    mutate(date = as_date(date, format = "%b %e, %Y"),
           price = str_replace(price, "\\n\\nestimate", "") %>% as.numeric) %>%
    filter(date >= from) %>%
    arrange(date)
}

# Builds the URL of a monthly StatCounter market share table in CSV format.
statcounter_url = function(path, stat_hidden, stat, device, from, to) {
  fromyear = from %>% strftime("%Y")
  frommonth = from %>% strftime("%m")

  toyear = to %>% strftime("%Y")
  tomonth = to %>% strftime("%m")

  str_c("https://gs.statcounter.com/", path, "/",
        str_to_lower(device), "/worldwide/chart.php?device=", device, "&device_hidden=", str_to_lower(device),
        "&statType_hidden=", stat_hidden, "&region_hidden=ww&granularity=monthly&statType=", stat, "&region=Worldwide",
        "&fromInt=", fromyear, frommonth, "&toInt=", toyear, tomonth,
        "&fromMonthYear=", fromyear, "-", frommonth, "&toMonthYear=", toyear, "-", tomonth,
        "&csv=1")
}

# Formatting -----------------------------------------------------------------

rename_worldometer_country = function(x) {
  mapping = c("Czech Republic (Czechia)" = "Czech",
              "Côte d'Ivoire" = "Cote d'Ivoire")

  ifelse(x %in% names(mapping), mapping[x], x)
}

rename_worldbank_country = function(x) {
  mapping = c("Russian Federation" = "Russia",
              "Korea, Rep." = "South Korea",
              "Korea, Dem. People's Rep." = "North Korea",
              "Iran, Islamic Rep." = "Iran",
              "Hong Kong SAR, China" = "Hong Kong",
              "Egypt, Arab Rep." = "Egypt",
              "Czech Republic" = "Czech",
              "Slovak Republic" = "Slovakia",
              "Macao SAR, China" = "Macao",
              "Congo, Dem. Rep." = "DR Congo",
              "Congo, Rep." = "Congo",
              "Yemen, Rep." = "Yemen",
              "Lao PDR" = "Laos",
              "Bahamas, The" = "Bahamas",
              "Brunei Darussalam" = "Brunei")

  ifelse(x %in% names(mapping), mapping[x], x)
}

make_percent = function(x, times) {
  (x * times) %>% round(1) %>% format(scientific = F, big.mark = ",", drop0trailing = T) %>% str_trim %>% {ifelse(. == "NA", ., str_c(., "%"))}
}

make_readable = function(x) case_when(abs(x) >= 1e12 ~ str_c(round(x/1e12, 1) %>% format(scientific = F, big.mark = ",", drop0trailing = T) %>% str_trim, "T"),
                                      abs(x) >= 1e9 ~ str_c(round(x/1e9, 1) %>% format(scientific = F, drop0trailing = T) %>% str_trim, "B"),
                                      abs(x) >= 1e6 ~ str_c(round(x/1e6, 1) %>% format(scientific = F, drop0trailing = T) %>% str_trim, "M"),
                                      abs(x) >= 1e3 ~ str_c(round(x/1e3, 1) %>% format(scientific = F, drop0trailing = T) %>% str_trim, "K"),
                                      T ~ round(x, 1) %>% format(scientific = F, drop0trailing = T) %>% str_trim)

make_numeric = function(x) {
  str_replace(x, ",", "") %>% {
    case_when(str_detect(., "T$") ~ as.numeric(str_replace(., "T", "")) * 1e12,
              str_detect(., "B$") ~ as.numeric(str_replace(., "B", "")) * 1e9,
              str_detect(., "M$") ~ as.numeric(str_replace(., "M", "")) * 1e6,
              str_detect(., "[Kk]$") ~ as.numeric(str_replace(., "[Kk]", "")) * 1e3)
  }
}

clean_name = function(name) {
  name %<>%
    str_replace_all(c("-* ADR([, ]+|$)" = "",
                      "Common Stock([, ]+|$)" = "",
                      "(?<=[ ,a-z])Co(rporation|rp)*([., ]+|$)" = "",
                      "(?<=[ ,a-z])(Inc|INC|Ltd|SA|AG|NV|SE|PLC|Mfg|Holdings*|Class [A-Z])([., ]+|$)" = "",
                      "[,& ]+$" = "",
                      "\\s+" = " ")) %>%
    str_trim

  case_when(name == "TAKE-TWO INTERACTIVE SOFTWARE" ~ "Take-Two Interactive",
            name == "QUALCOMM" ~ "Qualcomm",
            T ~ name)
}

clean_ceo_name = function(ceo) {
  str_replace_all(ceo, c("Mr\\.*\\s*" = "",
                         "Dr\\.*\\s*" = "",
                         "Ph\\.*D\\.*" = "",
                         "M\\.*B\\.*A\\.*" = "",
                         "J\\.*D\\.*" = "",
                         "D\\.*V\\.*M\\.*" = "",
                         "[, ]+$" = "")) %>%
    str_trim
}

convert_ticker = function(google) {
  google %>%
    str_replace("^(.+):(.+)$", "\\2.\\1") %>%
    str_replace_all(c("\\.KRX" = ".KS",
                      "\\.KOSDAQ" = ".KQ",
                      "\\.NYSE" = "",
                      "\\.NASDAQ" = "",
                      "\\.CVE" = ".V",
                      "\\.EPA" = ".PA",
                      "\\.SWX" = "\\.SW",
                      "\\.AMS" = "\\.AS",
                      "\\.HKG" = "\\.HK",
                      "\\.TPE" = ".TW",
                      "RO\\.SW" = "ROG\\.SW"))
}

# Tables ---------------------------------------------------------------------

my_datatable = function(tbl, paging = F, pageLength = 5, scrollY = unit(700, "lines"), caption = NULL) {
  DT::datatable(tbl,
                options = list(dom = "lfrtip",
                               paging = paging,
                               pageLength = pageLength,
                               searching = T,
                               ordering = T,
                               scrollX = T,
                               scrollY = scrollY,
                               fixedColumns = list(leftColumns = 1),
                               colReorder = list(realtime = F),
                               keys = T,
                               autoWidth = T,
                               initComplete = JS("function(settings, json) {",
                                                 "$(this.api().table().header()).css({'font-size': '14px'});",
                                                 "}")),
                extensions = c("FixedColumns", "ColReorder", "KeyTable"),
              rownames = F,
              caption = caption) %>%
    formatStyle(columns = 1:ncol(tbl), fontSize = "14px")
}

styled_table = function(tbl, caption, col_names = NULL) {
  tbl %>%
    kbl(escape = F, col.names = col_names, caption = caption) %>%
    kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                  full_width = F, position = "left")
}

# Correlation ----------------------------------------------------------------

pairwise_cor = function(x, y = NULL) {
  if (is.null(y)) {
    r = matrix(NA, nrow = ncol(x), ncol = ncol(x), dimnames = list(colnames(x), colnames(x)))
    w = matrix(NA, nrow = ncol(x), ncol = ncol(x), dimnames = list(colnames(x), colnames(x)))

    for (var1 in  colnames(x)) {
      for (var2 in colnames(x)) {
        r[var1, var2] = cor(x[[var1]], x[[var2]], use = "pairwise.complete.obs")
        w[var1, var2] = map2_lgl(!is.na(x[[var1]]), !is.na(x[[var2]]), ~all(.x, .y)) %>% sum
      }
    }
  }

  else {
    r = matrix(NA, nrow = ncol(x), ncol = ncol(y), dimnames = list(colnames(x), colnames(y)))
    w = matrix(NA, nrow = ncol(x), ncol = ncol(y), dimnames = list(colnames(x), colnames(y)))

    for (var1 in  colnames(x)) {
      for (var2 in colnames(y)) {
        r[var1, var2] = cor(x[[var1]], y[[var2]], use = "pairwise.complete.obs")
        w[var1, var2] = map2_lgl(!is.na(x[[var1]]), !is.na(y[[var2]]), ~all(.x, .y)) %>% sum
      }
    }
  }

  return(list(r = r, w = w))
}

weighted_mean = function(index_cor) {
  r = simplify2array(index_cor$r)
  w = simplify2array(index_cor$w)
  t = simplify2array(index_cor$w) %>% apply(1:2, function(x) sum(x, na.rm = T))
  apply(r * w, 1:2, function(x) sum(x, na.rm = T)) / t
}

# Weighted average of pairwise correlations computed over equally spaced
# intervals of the date column, either within x or between x and y.
interval_cor = function(.data, x = setdiff(names(.data), "date"), y = NULL, n_interval = 30) {
  .data %>%
    mutate(interval = cut(date, n_interval)) %>%
    group_by(interval) %>%
    group_map(~{
      cor = if (is.null(y)) pairwise_cor(select(.x, all_of(x)))
            else pairwise_cor(select(.x, all_of(x)), select(.x, all_of(y)))

      cor %>% list %>% setNames(as.character(unlist(.y)))
    }) %>%
    flatten %>%
    reverseList %>%
    weighted_mean
}

# Plotting -------------------------------------------------------------------

as_plotly = function(g) {
  ggplotly(g) %>% layout(xaxis = list(title = list(font = list(size = 16)), tickfont = list(size = 14)),
                         yaxis = list(title = list(font = list(size = 16)), tickfont = list(size = 14)),
                         legend = list(x = 1.02, y = 0.5, font = list(size = 14)))
}

# Layers of a horizontal bar chart, filled either with a single color or with
# the sign of the plotted variable.
horizontal_bars = function(variable) {
  bars = if (missing(variable)) {
    list(geom_col(fill = brewer_pal("qual", 4)(2)[2], color = "black", width = 0.7))
  }

  else {
    variable = enquo(variable)

    list(geom_col(mapping = aes(fill = factor(sign(!!variable), levels = c(-1, 1, 0))), color = "black", width = 0.7),
         scale_fill_brewer(type = "qual", palette = 4, guide = F))
  }

  c(bars,
    list(coord_flip(),
         theme(axis.ticks.y = element_blank())))
}

# Layers of a pie chart. Set border = T to keep the panel border, and
# axis_text = "all" to hide the labels of both axes instead of the y-axis alone.
pie_chart = function(border = F, axis_text = "y") {
  layers = list(scale_y_continuous(breaks = pretty_breaks(), labels = function(x) {percent(rev(x))}),
                scale_fill_manual(values = fill_color, guide = guide_legend(title = NULL)),
                coord_polar(theta = "y", direction = -1),
                labs(x = NULL, y = NULL),
                theme(panel.grid = element_blank(), axis.ticks.y = element_blank()),
                if (axis_text == "all") theme(axis.text = element_blank()) else theme(axis.text.y = element_blank()))

  if (border) layers else c(layers, list(theme(panel.border = element_blank())))
}

# Time series of an index, with an optional low-to-high ribbon.
index_plot = function(indexdata, title, from, ribbon = F) {
  g = indexdata %>% ggplot(mapping = if (ribbon) aes(x = date, y = close) else aes(x = date, y = price))

  if (ribbon) {
    g = g + geom_ribbon(mapping = aes(ymin = low, ymax = high), fill = line_color[1], alpha = 0.4)
  }

  g = g +
    geom_line(color = line_color[1]) +
    geom_point(data = indexdata %>% filter(date == max(date, na.rm = T)), color = line_color[2]) +
    scale_x_date(expand = c(0, 0)) +
    coord_cartesian(xlim = c(from, today())) +
    labs(x = "Date", y = title)

  g = ggplot_gtable(ggplot_build(g))
  g$layout$clip[g$layout$name == "panel"] = "off"

  ggdraw(g)
}

# Outliers -------------------------------------------------------------------

# Whiskers of a boxplot, separating the majority of the data from the upper and
# lower outliers.
outlier_limits = function(x) boxplot(x, range = 1, plot = F)$stats[c(1, 5), ]

outlier_group = function(x, limits = outlier_limits(x)) {
  case_when(x >= limits[1] & x <= limits[2] ~ "Main",
            x < limits[1] ~ "Low",
            x > limits[2] ~ "High") %>%
    factor(levels = c("High", "Main", "Low"))
}

# Facets the majority of the data and the outliers into separate panels, each
# with its own y-axis scale.
facet_outlier_group = function(labels = waiver(), main_expansion, outlier_expansion) {
  facet_grid_sc(rows = vars(group),
                scales = list(y = list(High = scale_y_continuous(expand = c(outlier_expansion, 0), labels = labels),
                                       Main = scale_y_continuous(expand = c(main_expansion, 0), labels = labels),
                                       Low = scale_y_continuous(expand = c(outlier_expansion, 0), labels = labels))),
                labeller = labeller(group = c(High = "Upper outlier", Main = "Majority", Low = "Lower outlier")))
}

# Shrinks the outlier panels of a plot faceted by facet_outlier_group, and
# returns the shrunk plot table together with the figure height it requires.
shrink_outlier_panels = function(g, main_height, outlier_to_main_ratio) {
  gt = ggplot_gtable(ggplot_build(g))

  outlier_panel = str_detect(gt$layout$name, "panel-[13]-1")

  fig_height = main_height + sum(outlier_panel) * main_height * outlier_to_main_ratio + 1/2

  gt$heights[gt$layout$t[outlier_panel]] = gt$heights[gt$layout$t[outlier_panel]] * outlier_to_main_ratio

  list(gt = gt, fig_height = fig_height)
}

# Smallest x-axis expansion that keeps the label of every data point inside the
# panel, searched in 0.05 steps up to max_expansion.
label_expansion = function(position, name_width, panelwidth, max_expansion = 2) {
  for (left_expansion in seq(0.05, max_expansion, by = 0.05)) {
    for (right_expansion in seq(0.05, max_expansion, by = 0.05)) {
      data_position = rescale(position, to = c(panelwidth * left_expansion / (1 + left_expansion + right_expansion),
                                               panelwidth * (1 + left_expansion) / (1 + left_expansion + right_expansion)))

      if (min(data_position - name_width / 2) >= 0 & max(data_position + name_width / 2) <= panelwidth) {
        return(c(left_expansion, right_expansion))
      }
    }
  }
}
