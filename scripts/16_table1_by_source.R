# ===== Step 16: Key characteristics and screening results by recruitment source =====
# Methods 2.2 says we present characteristics "overall and by recruitment source"
# (clinic, door-to-door, street market). This prints that table and saves it as a CSV.
#
# HOW TO USE
#   1. Run section 1. It prints column names that look like a recruitment-source variable.
#   2. Type that column's name into src_var below (keep the quotes) and run the rest.
#   3. If the codes are numbers, put the matching labels in src_labels.

library(tidyverse)
options(width = 200)

dat <- readRDS("/Users/feliciasong/Desktop/VIIDAI_scored.rds")

# --- 1. Find the recruitment-source column ----------------------------------
print(grep("recruit|source|site|sitio|lugar|location|venue|method|tipo|clinic|house|casa|market|mercado",
           names(dat), ignore.case = TRUE, value = TRUE))

src_var    <- "CHANGE_ME"   # <- the column that says where each person was recruited
src_labels <- NULL          # e.g. c("0" = "Clinic", "1" = "Door-to-door", "2" = "Street market")

if (!src_var %in% names(dat)) stop("Set src_var to the recruitment-source column name (see the list printed above).")
src <- as.character(dat[[src_var]])
if (!is.null(src_labels)) src <- unname(src_labels[src])
dat$source <- factor(src)
cat("\nPeople per recruitment source:\n"); print(table(dat$source, useNA = "ifany"))

# --- 2. Variables (1 = yes, 0 = no) ------------------------------------------
d <- dat %>%
  mutate(
    female          = as.numeric(sex == 0),
    ag_worker       = as.numeric(occupation == 0),
    domestic        = as.numeric(occupation == 1),
    migraine_yes    = as.numeric(migraine == "Yes"),
    neuropathic_yes = as.numeric(neuropathic == "Yes"),
    either_yes      = as.numeric(migraine_yes == 1 | neuropathic_yes == 1)
  )

rows <- tribble(
  ~var,                       ~label,                                   ~type,
  "age",                      "Age, years, mean (SD)",                  "cont",
  "female",                   "Female",                                 "bin",
  "indig_lang",               "Speaks an Indigenous language",          "bin",
  "ag_worker",                "Agricultural worker",                    "bin",
  "domestic",                 "Domestic worker/homemaker",              "bin",
  "health_cond_hypertension", "Hypertension",                           "bin",
  "health_cond_diabetes",     "Diabetes",                               "bin",
  "headache_3mo",             "Headaches in past 3 months",             "bin",
  "migraine_yes",             "Screened positive for migraine",         "bin",
  "pain",                     "Pain in past 7 days",                    "bin",
  "neuropathic_yes",          "Screened positive for neuropathic pain", "bin",
  "either_yes",               "Screened positive for either condition", "bin"
)

# --- 3. Helpers --------------------------------------------------------------
n_pct <- function(x) sprintf("%d (%.1f)", sum(x == 1, na.rm = TRUE), 100 * mean(x == 1, na.rm = TRUE))
m_sd  <- function(x) sprintf("%.1f (%.1f)", mean(x, na.rm = TRUE), sd(x, na.rm = TRUE))
fmt_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
groups <- levels(d$source)

# --- 4. Build the table --------------------------------------------------------
tab <- pmap_dfr(rows, function(var, label, type) {
  x    <- d[[var]]
  summ <- if (type == "cont") m_sd else n_pct
  out  <- tibble(Characteristic = label,
                 Answered = sum(!is.na(x)),
                 !!sprintf("Overall (N = %d)", nrow(d)) := summ(x))
  for (g in groups) {
    out[[sprintf("%s (n = %d)", g, sum(d$source == g, na.rm = TRUE))]] <- summ(x[d$source %in% g])
  }
  ok <- !is.na(x) & !is.na(d$source)
  p  <- if (type == "cont") {
    kruskal.test(x[ok], d$source[ok])$p.value
  } else {
    tab2 <- table(x[ok], droplevels(d$source[ok]))
    if (nrow(tab2) < 2) NA_real_ else
      tryCatch(fisher.test(tab2)$p.value,
               error = function(e) fisher.test(tab2, simulate.p.value = TRUE, B = 1e5)$p.value)
  }
  out$p <- fmt_p(p)
  out
})

cat("\n===== KEY CHARACTERISTICS BY RECRUITMENT SOURCE =====\n")
print(as.data.frame(tab), right = FALSE, row.names = FALSE)
cat("\nValues are n (%) or mean (SD); % = among those who answered.",
    "\np = Fisher's exact test (Kruskal-Wallis for age) comparing the recruitment sources.\n")

write_csv(tab, "/Users/feliciasong/Desktop/table1_by_source.csv")
