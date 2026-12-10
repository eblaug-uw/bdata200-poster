# ---- 1. Setup ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, scales, nflreadr, ggrepel)

# year ranges
growth_range <- c(2002, 2025)   # head-to-head
salary_range <- c(2014, 2024)   # salary charts: years both leagues cover

# data: read locally if present, otherwise download from the GitHub repo
data_dir    <- "data"
data_repo   <- "eblaug-uw/bdata200-poster"
data_branch <- "master"

read_data <- function(file, ...) {
  local_path <- file.path(data_dir, file)
  if (file.exists(local_path)) return(read_csv(local_path, ...))
  
  message("Not found locally; downloading ", file, " from GitHub")
  read_csv(paste0("https://raw.githubusercontent.com/", data_repo, "/",
                  data_branch, "/", data_dir, "/", file), ...)
}

# palette
league_cols  <- c(NBA = "#1D428A", NFL = "#D50A0A")
league_steps <- list(
  NBA = c("#1D428A", "#315CB0", "#577CC3", "#89A0CB", "#B6C2D7"),
  NFL = c("#D50A0A", "#E52626", "#DD5959", "#DB8787", "#DEB0B0")
)
neutral_cols <- c(text = "#222222", grid = "#E5E5E5", other = "#9E9E9E")

league_shades <- function(league, n) {
  league_steps[[league]][round(seq(1, 5, length.out = n))]
}

theme_poster <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      text                  = element_text(color = neutral_cols["text"]),
      plot.title            = element_text(face = "bold"),
      plot.title.position   = "plot",     # line titles up with the image edge
      plot.caption.position = "plot",
      panel.grid.minor      = element_blank(),
      panel.grid.major.x    = element_blank(),
      legend.position       = "bottom"
    )
}

# wrap long titles/subtitles instead of letting them run off the edge
wrap_title    <- function(x, width = 45) str_wrap(x, width)
wrap_subtitle <- function(x, width = 65) str_wrap(x, width)

# ---- 2. Data ----
# 2a. League-level (Forbes via Statista)
nfl_total_revenue <- read_data("nfl_total_revenue.csv") %>%
  rename(year = ...1, value = "League revenue in billion U.S. dollars") %>%
  mutate(year = as.numeric(substr(year, 1, 4)), league = "NFL")

nba_total_revenue <- read_data("nba_total_revenue.csv") %>%
  rename(season = ...1, value = "League revenue in billion U.S. dollars") %>%
  mutate(year = as.numeric(substr(season, 1, 4)) + 1,     # NBA season -> ending year
         league = "NBA") %>%
  select(-season)

nfl_franchise_value <- read_data("nfl_franchise_value.csv") %>%
  rename(year = ...1, value = "Franchise value in million U.S. dollars") %>%
  mutate(value = value / 1000, league = "NFL")             # millions -> billions

nba_franchise_value <- read_data("nba_franchise_value.csv") %>%
  rename(year = ...1, value = "Franchise value in billion U.S. dollars") %>%
  mutate(league = "NBA")

league_growth <- bind_rows(
  bind_rows(nfl_total_revenue, nba_total_revenue) %>%
    mutate(metric = "Total League Revenue"),
  bind_rows(nfl_franchise_value, nba_franchise_value) %>%
    mutate(metric = "Average Franchise Value")
) %>%
  filter(between(year, growth_range[1], growth_range[2])) %>%
  group_by(league, metric) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(growth_index = value / first(value) * 100) %>%
  ungroup() %>%
  mutate(metric = factor(metric, levels = c("Total League Revenue", "Average Franchise Value")))

# 2b. NFL player base salaries (Over The Cap via nflreadr)
nfl_contracts <- load_contracts()

nfl_draft <- nfl_contracts %>%
  group_by(otc_id) %>%
  summarise(draft_year = first(na.omit(draft_year)))      # NA if undrafted

nfl_player_seasons <- nfl_contracts %>%
  select(otc_id, season_history) %>%
  unnest(season_history) %>%                               # one row per player-season
  filter(year != "Total") %>%
  mutate(year = as.numeric(year)) %>%
  filter(base_salary > 0, cap_number > 0) %>%              # drop void years
  distinct(otc_id, year, team, .keep_all = TRUE) %>%       # repeated contract rows
  group_by(otc_id, year) %>%
  summarise(salary = sum(base_salary), .groups = "drop") %>%   # traded players, $M
  left_join(nfl_draft, by = "otc_id") %>%
  group_by(otc_id) %>%
  mutate(season_number = year - coalesce(draft_year, min(year)) + 1) %>%
  ungroup() %>%
  filter(between(year, salary_range[1], salary_range[2]))

count(nfl_player_seasons, year)
summary(nfl_player_seasons$season_number)

# 2c. NBA player salaries (Spotrac/RealGM via gabriel1200/site_Data)
nba_salaries <- read_data("nba_salaries_master.csv")

nba_player_seasons <- nba_salaries %>%
  group_by(nba_id, player, year) %>%
  summarise(salary = sum(salary) / 1e6, .groups = "drop") %>%   # one row per player-season, $M
  group_by(id = coalesce(as.character(nba_id), player)) %>%     # name when ID is missing
  mutate(season_number = year - min(year) + 1) %>%              # 1 = first paid season
  ungroup() %>%
  filter(between(year, salary_range[1], salary_range[2]))

count(nba_player_seasons, year)

# 2d. Combined salaries with career stage
player_salaries <- bind_rows(
  nba_player_seasons %>% select(year, salary, season_number) %>% mutate(league = "NBA"),
  nfl_player_seasons %>% select(year, salary, season_number) %>% mutate(league = "NFL")
) %>%
  mutate(career_stage = cut(season_number,
                            breaks = c(0, 1, 4, 7, 10, Inf),
                            labels = c("Rookie (Year 1)", "2-4 Years", "5-7 Years",
                                       "8-10 Years", "11+ Years")))

count(player_salaries, league, career_stage)

# 2e. National media deals (average per year, $B)
media_deals <- tribble(
  ~league, ~deal, ~partner, ~annual_value,
  "NBA", "Old", "Disney", 1.40,
  "NBA", "Old", "TNT",    1.40,   # still needs a source
  "NBA", "New", "Disney", 2.60,
  "NBA", "New", "NBC",    2.50,
  "NBA", "New", "Amazon", 1.80,
  "NFL", "Old", "Disney", 1.90,
  "NFL", "Old", "Fox",    1.76,
  "NFL", "Old", "CBS",    1.00,
  "NFL", "Old", "NBC",    0.95,
  "NFL", "New", "Disney", 2.70,
  "NFL", "New", "Fox",    2.20,
  "NFL", "New", "CBS",    2.10,
  "NFL", "New", "NBC",    2.00,
  "NFL", "New", "Amazon", 1.00
) %>%
  mutate(deal = factor(deal, levels = c("Old", "New")))

media_deals %>% group_by(league, deal) %>% summarise(total = sum(annual_value))

# 2f. Regular-season viewership (Nielsen via Sportcal/Statista), averaged by media deal
nfl_viewers <- read_data("nfl_viewership.csv", n_max = 18) %>%   # skip notes at the bottom
  rename(year = 1, viewers = 2) %>%
  mutate(league = "NFL",
         deal   = case_when(between(year, 2014, 2022) ~ "Old",
                            year >= 2023              ~ "New"))

nba_viewers <- read_data("nba_viewership.csv", n_max = 7) %>%
  rename(season = 1, viewers = 2) %>%
  mutate(year   = as.numeric(substr(season, 1, 4)) + 1,          # ending year
         league = "NBA",
         deal   = case_when(between(year, 2017, 2025) ~ "Old",
                            year >= 2026              ~ "New")) %>%
  select(-season)

viewers_by_deal <- bind_rows(nfl_viewers, nba_viewers) %>%
  filter(!is.na(deal)) %>%
  group_by(league, deal) %>%
  summarise(avg_viewers = mean(viewers),
            seasons     = n(),
            first_year  = min(year),
            last_year   = max(year),
            .groups = "drop")

viewers_by_deal

# 2g. Team operating costs (Forbes)
team_financials <- bind_rows(
  read_data("nba_team_financials_2025.csv",
            col_types = cols(financial_season = col_character())),
  read_data("nfl_team_financials_2026.csv",
            col_types = cols(financial_season = col_character()))
) %>%
  mutate(operating_costs = revenue - operating_income,         # $M
         cost_share      = operating_costs / revenue)          # share of revenue spent

team_financials %>%
  group_by(league) %>%
  summarise(teams          = n(),
            avg_revenue    = mean(revenue),
            avg_costs      = mean(operating_costs),
            avg_cost_share = mean(cost_share))

# 2h. Growth from old to new deal: media money vs viewers
deal_growth <- bind_rows(
  media_deals %>%
    group_by(league, deal) %>%
    summarise(value = sum(annual_value), .groups = "drop") %>%
    mutate(metric = "Media money per year"),
  viewers_by_deal %>%
    select(league, deal, value = avg_viewers) %>%
    mutate(metric = "Viewers per game")
) %>%
  mutate(deal = as.character(deal)) %>%
  pivot_wider(names_from = deal, values_from = value) %>%
  mutate(pct_change = (New / Old - 1) * 100)

deal_growth

# ---- 3. League panels ----

# Media deals: slope chart
plot_media_slope <- function(lg, deal_years) {
  d <- media_deals %>%
    filter(league == lg) %>%
    complete(league, partner, deal, fill = list(annual_value = 0)) %>%  # 0 = not a partner
    group_by(partner) %>%
    mutate(partner_total = sum(annual_value)) %>%
    ungroup() %>%
    mutate(partner = fct_reorder(partner, partner_total, .desc = TRUE), # biggest = darkest
           label   = if_else(annual_value == 0, as.character(partner),
                             paste0(partner, "  ",
                                    label_dollar(accuracy = 0.01, suffix = "B")(annual_value))))
  
  line_shades <- colorRampPalette(league_steps[[lg]][1:4])(n_distinct(d$partner))
  totals      <- d %>% group_by(deal) %>% summarise(total = sum(annual_value))
  fmt         <- label_dollar(accuracy = 0.1, suffix = "B")
  
  ggplot(d, aes(x = deal, y = annual_value, group = partner, color = partner)) +
    geom_line(linewidth = 1.5) +
    geom_point(size = 3.5) +
    geom_text_repel(data = filter(d, deal == "Old"), aes(label = label),
                    color = neutral_cols[["text"]], nudge_x = -0.12, hjust = 1,
                    direction = "y", segment.color = NA, size = 4) +
    geom_text_repel(data = filter(d, deal == "New"), aes(label = label),
                    color = neutral_cols[["text"]], nudge_x = 0.12, hjust = 0,
                    direction = "y", segment.color = NA, size = 4) +
    scale_color_manual(values = line_shades) +
    scale_x_discrete(labels = deal_years, expand = expansion(add = 0.9)) +
    scale_y_continuous(labels = fmt) +
    labs(
      title    = wrap_title(paste0(lg, " TV partners now pay ", fmt(totals$total[2]),
                                   " a year, up from ", fmt(totals$total[1]))),
      subtitle = "Average per year, by partner",
      x = NULL, y = NULL
    ) +
    theme_poster() +
    theme(legend.position = "none")
}

fig_nba_media <- plot_media_slope(
  "NBA", deal_years = c(Old = "Old deal\n2016-17 to 2024-25", New = "New deal\n2025-26 to 2035-36"))
fig_nfl_media <- plot_media_slope(
  "NFL", deal_years = c(Old = "Old deals\n2014-2022", New = "New deals\n2023-2033"))

# Money vs viewers: arrow chart
growth_limit <- max(deal_growth$pct_change) * 1.2          # same x-axis for both leagues

plot_growth <- function(lg) {
  d <- deal_growth %>%
    filter(league == lg) %>%
    mutate(metric = factor(metric, levels = c("Viewers per game", "Media money per year")))
  
  money   <- round(d$pct_change[d$metric == "Media money per year"])
  viewers <- round(d$pct_change[d$metric == "Viewers per game"])
  
  ggplot(d, aes(y = metric, color = metric)) +
    geom_segment(aes(x = 0, xend = pct_change, yend = metric), linewidth = 2.5,
                 arrow = arrow(length = unit(0.4, "cm"), type = "closed")) +
    geom_text(aes(x = pct_change, label = paste0("+", round(pct_change), "%")),
              hjust = -0.4, fontface = "bold", size = 5) +
    scale_color_manual(values = c("Media money per year" = league_steps[[lg]][1],
                                  "Viewers per game"     = league_steps[[lg]][3])) +
    scale_x_continuous(limits = c(0, growth_limit), labels = function(x) paste0(x, "%")) +
    labs(
      title    = wrap_title(paste0(lg, " media money rose ", money, "%; viewers rose ", viewers, "%"), 60),
      subtitle = "Change from the old media deal to the new one",
      x = NULL, y = NULL
    ) +
    theme_poster() +
    theme(legend.position = "none",
          panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_line(color = neutral_cols[["grid"]]))
}

fig_nba_growth <- plot_growth("NBA")
fig_nfl_growth <- plot_growth("NFL")

# Operating costs: scatter
cost_limits <- c(0, max(team_financials$revenue) * 1.05)   # same axes for both leagues

plot_costs <- function(lg) {
  d <- team_financials %>%
    filter(league == lg) %>%
    mutate(label = if_else(rank(-revenue) <= 3 | operating_income < 0, team, ""))  # top 3 + money-losers
  avg_share <- mean(d$cost_share)
  
  ggplot(d, aes(x = revenue, y = operating_costs)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = neutral_cols[["other"]]) +
    annotate("text", x = cost_limits[2] * 0.97, y = cost_limits[2] * 0.97,
             label = "break-even", angle = 45, vjust = -0.5,
             color = neutral_cols[["other"]], size = 3.5) +
    geom_point(aes(color = franchise_value / 1000), size = 3.5, alpha = 0.9) +
    geom_text_repel(aes(label = label), size = 3.5, color = neutral_cols[["text"]],
                    box.padding = 0.6, point.padding = 0.3, min.segment.length = 0,
                    segment.color = neutral_cols[["other"]], max.overlaps = Inf) +
    scale_x_continuous(labels = label_dollar(suffix = "M"), limits = cost_limits) +
    scale_y_continuous(labels = label_dollar(suffix = "M"), limits = cost_limits) +
    scale_color_gradient(low = league_steps[[lg]][4], high = league_steps[[lg]][1],
                         breaks = breaks_pretty(n = 3),
                         labels = label_dollar(accuracy = 1, suffix = "B"),
                         name = "Franchise value",
                         guide = guide_colorbar(barwidth = unit(5, "cm"))) +
    coord_equal() +
    labs(
      title    = wrap_title(paste0(lg, " teams spend ", round(avg_share * 100),
                                   "¢ of every revenue dollar to operate")),
      subtitle = wrap_subtitle(paste0("Revenue vs. operating costs, one dot per team (n = ", nrow(d), ")")),
      x = "Revenue", y = "Operating costs"
    ) +
    theme_poster()
}

fig_nba_costs <- plot_costs("NBA")
fig_nfl_costs <- plot_costs("NFL")

# Salaries by career stage: boxplots
salary_limit <- max(player_salaries$salary)              # same y-axis for both leagues
pay_measure  <- c(NBA = "salary", NFL = "base salary")   # what each league's number is

plot_salary <- function(lg) {
  other <- setdiff(names(league_cols), lg)               # the other league
  d     <- player_salaries %>% filter(league == lg)
  
  medians <- d %>% group_by(career_stage) %>%
    summarise(med = median(salary), .groups = "drop")
  other_medians <- player_salaries %>% filter(league == other) %>%
    group_by(career_stage) %>% summarise(med = median(salary), .groups = "drop")
  
  fmt     <- label_dollar(accuracy = 0.1, suffix = "M")
  rookie  <- fmt(medians$med[medians$career_stage == "Rookie (Year 1)"])
  veteran <- fmt(medians$med[medians$career_stage == "11+ Years"])
  
  ggplot(d, aes(x = career_stage, y = salary)) +
    geom_boxplot(fill = league_steps[[lg]][3], color = neutral_cols[["text"]],
                 outlier.color = league_cols[[lg]], outlier.alpha = 0.25,
                 outlier.size = 0.8, width = 0.6) +
    geom_line(data = other_medians, aes(x = career_stage, y = med, group = 1),
              color = league_cols[[other]], linetype = "dashed", linewidth = 1) +
    geom_point(data = other_medians, aes(x = career_stage, y = med),
               color = league_cols[[other]], size = 2.5) +
    annotate("text", x = 5.4, y = last(other_medians$med),
             label = paste0(other, " median\n", pay_measure[[other]]),
             color = league_cols[[other]], hjust = 0, size = 3.5,
             fontface = "bold", lineheight = 0.9) +
    scale_x_discrete(expand = expansion(add = c(0.6, 1.3))) +     # room for the label
    scale_y_continuous(labels = label_dollar(suffix = "M"), limits = c(0, salary_limit)) +
    labs(
      title    = wrap_title(paste0(lg, " median ", pay_measure[[lg]], ": ", rookie,
                                   " as a rookie, ", veteran, " at 11+ years"), 60),
      subtitle = wrap_subtitle(paste0("Annual ", pay_measure[[lg]], " by career stage, ",
                                      salary_range[1], "-", salary_range[2],
                                      " (n = ", format(nrow(d), big.mark = ","),
                                      " player-seasons). Dashed line: ", other, " median."), 85),
      x = NULL, y = paste0("Annual ", pay_measure[[lg]])
    ) +
    theme_poster()
}

fig_nba_salary <- plot_salary("NBA")
fig_nfl_salary <- plot_salary("NFL")

# ---- 4. Head-to-head ----
endpoint_labels <- league_growth %>%
  filter(year == growth_range[2]) %>%
  mutate(label = paste0(round(growth_index / 100, 1), "x"))

fig_growth <- ggplot(league_growth,
                     aes(x = year, y = growth_index, color = league)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = neutral_cols["other"]) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.8) +
  geom_text(data = endpoint_labels, aes(label = label),
            hjust = -0.25, size = 5, fontface = "bold", show.legend = FALSE) +
  facet_wrap(~ metric, ncol = 2, scales = "free_y") +
  scale_color_manual(values = league_cols) +
  scale_x_continuous(breaks = seq(growth_range[1], growth_range[2], by = 4),
                     expand = expansion(mult = c(0.03, 0.15))) +
  labs(
    title    = "NBA franchise values grew faster, even though the NFL is bigger",
    subtitle = paste0("Growth index, ", growth_range[1], " = 100"),
    x = NULL, y = "Growth index", color = NULL,
    caption  = "Source: Forbes via Statista. Not adjusted for inflation. NBA seasons shown by ending year; NFL 2025 revenue is an estimate. Y-axes differ by panel."
  ) +
  theme_poster()

# ---- 5. Save ----
dir.create("figures", showWarnings = FALSE)

save_fig <- function(plot, name, width, height) {
  ggsave(file.path("figures", paste0(name, ".png")), plot,
         width = width, height = height, units = "in",
         dpi = 300, bg = "white")
}

# head-to-head
save_fig(fig_growth,     "head_to_head_growth",        11, 5.5)

# NBA panel
save_fig(fig_nba_media,  "nba_media_deal",              7, 6)
save_fig(fig_nba_growth, "nba_money_vs_viewers",        8, 3.5)
save_fig(fig_nba_costs,  "nba_operating_costs",         7, 7)
save_fig(fig_nba_salary, "nba_salary_by_career_stage",  9, 5.5)

# NFL panel
save_fig(fig_nfl_media,  "nfl_media_deal",              7, 6)
save_fig(fig_nfl_growth, "nfl_money_vs_viewers",        8, 3.5)
save_fig(fig_nfl_costs,  "nfl_operating_costs",         7, 7)
save_fig(fig_nfl_salary, "nfl_salary_by_career_stage",  9, 5.5)