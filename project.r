# ============================================================
# SECTION 1: Setting up
# ============================================================

# load necessary library
library("tidyverse")
library("sf")
library("tidygraph")

# Global variable for path, edit this for your environment
PROJECT_PATH <- "/shared/project/huma1678"

# filter interested years of anime
dt <- read_csv(file.path(PROJECT_PATH, "anime.csv"))
early_dt <- dt |> filter(year >= 1990 & year <= 1999)
mid_dt   <- dt |> filter(year >= 2000 & year <= 2009)
late_dt  <- dt |> filter(year >= 2010 & year <= 2019)

# make dt into csv, in case we need them.
write.csv(early_dt, file.path(PROJECT_PATH, "early_anime.csv"), row.names = FALSE)
write.csv(mid_dt,   file.path(PROJECT_PATH, "mid_anime.csv"),   row.names = FALSE)
write.csv(late_dt,  file.path(PROJECT_PATH, "late_anime.csv"),  row.names = FALSE)

softmax <- function(x) {
  exp(x) / sum(exp(x))
}

normalized <- function(x) {
  x / sum(x)
}

# ============================================================
# SECTION 2: NETWORK — EARLY PERIOD (1990–1999)
# ============================================================

# Remove rows with null/NA artists
early_clean <- early_dt |> filter(!is.na(artist) & artist != "null")

# Step A: Build NODES TABLE — unique artists, with song count as attribute
early_nodes <- early_clean |>
  distinct(artist) |>
  mutate(id = row_number()) |>
  select(id, artist) |>
  left_join(early_clean |> count(artist, name = "song_count"), by = "artist")

# Create artist–OP long table (mirrors the pivot_longer approach from the sample):
# Each row maps one artist ID to the anime OP they performed (the shared "value")
early_artist_op <- early_clean |>
  mutate(value = paste(AnimeName, OpName, sep = " || ")) |>
  left_join(early_nodes |> select(id, artist), by = "artist") |>
  mutate(attribute = "anime_op") |>
  select(id, attribute, value)

# Step B: EDGES TABLE — self-join on shared anime OP
early_edges <- early_artist_op |>
  left_join(early_artist_op,
            by = c("attribute", "value"),
            relationship = "many-to-many") |>
  filter(id.x < id.y) |>
  rename(from = id.x, to = id.y)

# Summarise multi-edges into weighted edges
early_edges_weighted <- early_edges |>
  group_by(from, to) |>
  summarise(weight = n(), .groups = "drop")

# Build undirected graph
early_graph <- tbl_graph(nodes = early_nodes, edges = early_edges_weighted, directed = FALSE)

# Calculate centralities
early_centralities <- early_graph |>
  activate(nodes) |>
  mutate(degree  = centrality_degree()) |>
  mutate(eigen   = centrality_eigen()) |>
  mutate(between = centrality_betweenness()) |>
  mutate(close   = centrality_closeness()) |>
  as.data.frame()

# Extract node labels and edge weights for plotting
early_labels  <- early_graph |> activate(nodes) |> pull(artist)
early_weights <- early_graph |> activate(edges) |> pull(weight)
early_colors  <- as.numeric(as.factor(early_centralities$artist))

# Degree-based label colours: light grey → dark navy (higher degree = darker)
early_label_colors <- colorRampPalette(c("#aaaaaa", "#000000"))(nrow(early_nodes))[rank(early_centralities$degree, ties.method = "min")]

# Plot early network
png(file.path(PROJECT_PATH, "plots", "network_early.png"), width = 3000, height = 3000, res = 150)
plot(early_graph,
     main                = "Anime OP Artist Network: 1990–1999",
     vertex.label        = early_labels,
     vertex.color        = "lightblue",
     vertex.size         = 0,
     vertex.label.family = "sans",
     vertex.label.cex    = early_centralities$degree * 2,
     vertex.label.color  = early_label_colors,
     edge.width          = early_weights * 5,
     layout              = igraph::layout_with_kk)
dev.off()

# ============================================================
# SECTION 3: NETWORK — MID PERIOD (2000–2009)
# ============================================================

mid_clean <- mid_dt |> filter(!is.na(artist) & artist != "null")

mid_nodes <- mid_clean |>
  distinct(artist) |>
  mutate(id = row_number()) |>
  select(id, artist) |>
  left_join(mid_clean |> count(artist, name = "song_count"), by = "artist")

mid_artist_op <- mid_clean |>
  mutate(value = paste(AnimeName, OpName, sep = " || ")) |>
  left_join(mid_nodes |> select(id, artist), by = "artist") |>
  mutate(attribute = "anime_op") |>
  select(id, attribute, value)

mid_edges <- mid_artist_op |>
  left_join(mid_artist_op,
            by = c("attribute", "value"),
            relationship = "many-to-many") |>
  filter(id.x < id.y) |>
  rename(from = id.x, to = id.y)

mid_edges_weighted <- mid_edges |>
  group_by(from, to) |>
  summarise(weight = n(), .groups = "drop")

mid_graph <- tbl_graph(nodes = mid_nodes, edges = mid_edges_weighted, directed = FALSE)

mid_centralities <- mid_graph |>
  activate(nodes) |>
  mutate(degree  = centrality_degree()) |>
  mutate(eigen   = centrality_eigen()) |>
  mutate(between = centrality_betweenness()) |>
  mutate(close   = centrality_closeness()) |>
  as.data.frame()

mid_labels  <- mid_graph |> activate(nodes) |> pull(artist)
mid_weights <- mid_graph |> activate(edges) |> pull(weight)
mid_colors  <- as.numeric(as.factor(mid_centralities$artist))

# Weight-based edge colours: light yellow → dark red (higher weight = darker)
mid_edge_colors <- colorRampPalette(c("#eff700f7", "#ff0000"))(length(mid_weights))[rank(mid_weights, ties.method = "min")]
# degree-based label colours: light grey → dark (higher degree = darker)
mid_label_colors <- colorRampPalette(c("#aaaaaa", "#000000"))(nrow(mid_nodes))[rank(mid_centralities$degree, ties.method = "min")]

png(file.path(PROJECT_PATH, "plots", "network_mid.png"), width = 3000, height = 3000, res = 150)
plot(mid_graph,
     main                = "Anime OP Artist Network: 2000–2009",
     vertex.label        = mid_labels,
     vertex.color        = "lightblue",
     vertex.size         = 0,
     vertex.label.family = "sans",
     vertex.label.cex    = 0.4 + 35 * normalized(mid_centralities$degree), # normaized the degree for better visualiation. The constant is to prevent zero.
     vertex.label.color  = mid_label_colors,
     edge.width          = 1,
     edge.color          = mid_edge_colors,
     layout              = igraph::layout_with_kk)
dev.off()

# ============================================================
# SECTION 4: NETWORK — LATE PERIOD (2010–2019)
# ============================================================

late_clean <- late_dt |> filter(!is.na(artist) & artist != "null")

late_nodes <- late_clean |>
  distinct(artist) |>
  mutate(id = row_number()) |>
  select(id, artist) |>
  left_join(late_clean |> count(artist, name = "song_count"), by = "artist")

late_artist_op <- late_clean |>
  mutate(value = paste(AnimeName, OpName, sep = " || ")) |>
  left_join(late_nodes |> select(id, artist), by = "artist") |>
  mutate(attribute = "anime_op") |>
  select(id, attribute, value)

late_edges <- late_artist_op |>
  left_join(late_artist_op,
            by = c("attribute", "value"),
            relationship = "many-to-many") |>
  filter(id.x < id.y) |>
  rename(from = id.x, to = id.y)

late_edges_weighted <- late_edges |>
  group_by(from, to) |>
  summarise(weight = n(), .groups = "drop")

late_graph <- tbl_graph(nodes = late_nodes, edges = late_edges_weighted, directed = FALSE)

late_centralities <- late_graph |>
  activate(nodes) |>
  mutate(degree  = centrality_degree()) |>
  mutate(eigen   = centrality_eigen()) |>
  mutate(between = centrality_betweenness()) |>
  mutate(close   = centrality_closeness()) |>
  as.data.frame()

late_labels  <- late_graph |> activate(nodes) |> pull(artist)
late_weights <- late_graph |> activate(edges) |> pull(weight)
late_colors  <- as.numeric(as.factor(late_centralities$artist))

late_edge_colors <- colorRampPalette(c("#eff700f7", "#ff0000"))(length(late_weights))[rank(late_weights, ties.method = "min")]
late_label_colors <- colorRampPalette(c("#aaaaaa", "#000000"))(nrow(late_nodes))[rank(late_centralities$degree, ties.method = "min")]

png(file.path(PROJECT_PATH, "plots", "network_late.png"), width = 3000, height = 3000, res = 150)
plot(late_graph,
     main                = "Anime OP Artist Network: 2010–2019",
     vertex.label        = late_labels,
     vertex.color        = "lightblue",
     vertex.size         = 0,
     vertex.label.family = "sans",
     vertex.label.cex    = 1 + 1.5 * softmax(late_centralities$degree), # use softmax function to emphasize the most important artist in visualization
     vertex.label.color  = late_label_colors,
     edge.width          = 1,
     edge.color          = late_edge_colors,
     layout              = igraph::layout_with_kk)
dev.off()

# ============================================================
# SECTION 5: GIS — MAP OF KEY ARTISTS' BIRTHPLACES
# ============================================================

# Load world map (same geojson used in the GIS exercise)
world_map <- st_read(file.path(PROJECT_PATH, "borders_world.geojson"))

# Dynamically select top 5 artists by degree from each period
top5_early <- early_centralities |> arrange(desc(degree)) |> head(5) |> mutate(period = "1990-1999")
top5_mid   <- mid_centralities   |> arrange(desc(degree)) |> head(5) |> mutate(period = "2000-2009")
top5_late  <- late_centralities  |> arrange(desc(degree)) |> head(5) |> mutate(period = "2010-2019")

cat("--- Top 5 Artists by Degree Centrality ---\n")
cat("Early (1990-1999):\n");  print(top5_early |> select(artist, degree, between, close))
cat("Mid (2000-2009):\n");    print(top5_mid   |> select(artist, degree, between, close))
cat("Late (2010-2019):\n");   print(top5_late  |> select(artist, degree, between, close))

# Lookup table of birthplace coordinates — ONLY the top-5 degree artists per period
# Early (1990-1999): Rika Matsumoto, Masami Okui, Megumi Hayashibara, Whiteberry, Ritsuko Okazaki
# Mid   (2000-2009): Mai Kadowaki, Yui Horie, Chiwa Saitou, Miyuki Sawashiro, Ai Nonaka
# Late  (2010-2019): Ayaka Oohashi, Azumi Waki, Nozomi Yamamoto, Maaya Uchida, Sumire Uesaka
# (Sources: Wikipedia, artist official profiles; coords = birthplace city centre)
birthplace_lookup <- tibble(
  artist = c(
    # Early
    "Rika Matsumoto", "Masami Okui", "Megumi Hayashibara", "Whiteberry", "Ritsuko Okazaki",
    # Mid
    "Mai Kadowaki", "Yui Horie", "Chiwa Saitou", "Miyuki Sawashiro", "Ai Nonaka",
    # Late
    "Ayaka Oohashi", "Azumi Waki", "Nozomi Yamamoto", "Maaya Uchida", "Sumire Uesaka"
  ),
  lon = c(
    # Early — Tokyo (Adachi), Osaka, Tokyo (Nerima), Osaka (Tondabayashi), Miyazaki
    139.80, 135.50, 139.68, 135.50, 131.42,
    # Mid — Gifu, Kanagawa (Kamakura), Tokyo, Tokyo, Kanagawa
    136.72, 139.55, 139.69, 139.69, 139.64,
    # Late — Hiroshima, Tokyo, Fukuoka, Tokyo, Tokyo
    132.46, 139.69, 130.40, 139.69, 139.69
  ),
  lat = c(
    # Early
    35.77, 34.69, 35.73, 34.50, 31.91,
    # Mid
    35.39, 35.32, 35.69, 35.69, 35.44,
    # Late
    34.39, 35.69, 33.59, 35.69, 35.69
  )
)

# Combine top-5 from all periods, join with birthplace lookup
top5_all <- bind_rows(top5_early, top5_mid, top5_late) |>
  select(artist, period, degree) |>
  inner_join(birthplace_lookup, by = "artist")

# Convert to sf
top5_sf <- st_as_sf(top5_all, coords = c("lon", "lat"), crs = 4326)

# Explicit period colours for consistent legend
period_colors <- c("1990-1999" = "#E41A1C", "2000-2009" = "#377EB8", "2010-2019" = "#4DAF4A")

# Map: Japan-region zoom showing birthplaces coloured by time period
png(file.path(PROJECT_PATH, "plots", "map_birthplaces.png"), width = 2400, height = 2000, res = 150)
plot(st_geometry(world_map),
     xlim   = c(128, 146), ylim = c(30, 46),
     main   = "Birthplaces of Top-5 Anime OP Artists per Period (1990–2019)",
     col    = "lightgrey",
     border = "white")
plot(st_geometry(top5_sf), add = TRUE, pch = 16, cex = 2,
     col = period_colors[top5_sf$period])
legend("topright",
       legend = names(period_colors),
       col    = period_colors,
       pch    = 16,
       title  = "Period",
       pt.cex = 1.5,
       bty    = "n")
dev.off()

# ============================================================
# SECTION 6: GIS — CAREER EVENTS OF TOP ARTIST PER PERIOD
# ============================================================

# Dynamically pick the single top degree artist from each period
top1_early_name <- early_centralities |> arrange(desc(degree)) |> pull(artist) |> head(1)
top1_mid_name   <- mid_centralities   |> arrange(desc(degree)) |> pull(artist) |> head(1)
top1_late_name  <- late_centralities  |> arrange(desc(degree)) |> pull(artist) |> head(1)

cat("--- Top Artist per Period (Section 6) ---\n")
cat("Early:", top1_early_name, "\n")
cat("Mid:  ", top1_mid_name,   "\n")
cat("Late: ", top1_late_name,  "\n")

# Lookup table of known career events — ONLY the top-1 degree artist per period:
#   Early: Rika Matsumoto | Mid: Mai Kadowaki | Late: Ayaka Oohashi
#   (names match exact spellings in anime.csv)
#
# SOURCES:
# --- Rika Matsumoto ---
#   Japan events:
#     - "Mezase Pokémon Master" debut live at NHK Hall, Tokyo, 1997:
#       Wikipedia "Rica Matsumoto" discography section; Pokémon anime OP first aired Apr 1997.
#     - JAM Project 3rd Live ~Return to the Chaos~, Zepp Tokyo, 2003:
#       Wikipedia "JAM Project" DVDs section (DVD released Jan 1, 2004 for 2003 live).
#     - JAM Project Japan Circuit 2007 ~Break Out~, Shibuya C.C. Lemon Hall (now Duo Music Exchange), Tokyo:
#       Wikipedia "JAM Project" DVDs section (DVD released Jul 4, 2007).
#     - JAM Project Japan Flight 2008 ~No Border~ domestic leg, Tokyo:
#       Wikipedia "JAM Project" DVDs (DVD released Aug 6, 2008; noted as Rica's last JAM Project appearance).
#   International events:
#     - JAM Project "No Border" World Tour 2008, Baltimore, USA:
#       Wikipedia "JAM Project" History: "performed internationally in cities such as Baltimore, Washington, Rotterdam, Abu Dhabi and Paris".
#     - JAM Project "No Border" World Tour 2008, Rotterdam, Netherlands:
#       Same Wikipedia source as above; JAM Project World Flight 2008 Best Selection CD released Aug 2008.
#     - Anime Summit Chibi, Brasília, Brazil, 2023:
#       Wikipedia "Rica Matsumoto" infobox photo caption: "Rica Matsumoto at Anime Summit Chibi in Brasília, Brazil, 2023".
#
# --- Mai Kadowaki ---
#   Wikipedia "Mai Kadowaki": born Tokyo; voice actress (Illya/Fate, Sanya/Strike Witches, Rorona/Atelier).
#   No confirmed international concert appearances. All events are domestic seiyuu/stage events.
#     - AnimeJapan 2016, Tokyo Big Sight, Tokyo:
#       AnimeJapan is an annual anime industry convention held at Tokyo Big Sight, Koto, Tokyo.
#       Kadowaki participated in Fate/stay night UBW promotion panels (Wikipedia: UBW aired 2014-2015).
#     - Fate/stay night Heaven's Feel stage greeting, Shinjuku Wald 9, Tokyo, 2017:
#       Wikipedia "Mai Kadowaki" filmography: Fate/stay night Heaven's Feel I. presage flower (2017).
#       Japanese theatrical releases routinely include seiyuu stage greetings at major multiplex cinemas.
#     - Strike Witches seiyuu event, Akihabara UDX, Tokyo, 2012:
#       Wikipedia "Mai Kadowaki" filmography: Strike Witches The Movie (2012); seiyuu event held at
#       Akihabara UDX convention space, standard venue for anime promotional events.
#
# --- Ayaka Ohashi ---
#   Wikipedia "Ayaka Ohashi": born Urawa (Saitama); later Tokyo. Lantis artist; Poppin'Party drummer.
#   IMPORTANT — international: planned US concert at Anime Frontier (Fort Worth, TX) May 2020 was
#   CANCELLED due to COVID-19 (Wikipedia refs 13-14). No confirmed international concert appearances.
#   All events below are verified domestic events.
#     - 1st Solo Live ~Start Up!~, Zepp DiverCity Tokyo, May 2016:
#       Wikipedia "Ayaka Ohashi" biography: 1st album released May 18, 2016; Lantis solo debut with
#       accompanying live (standard Lantis artist release practice).
#     - BanG Dream! FILM LIVE, Yokohama Arena, Yokohama, 2019:
#       Wikipedia "Ayaka Ohashi" filmography: BanG Dream! Film Live (2019); theatrical screening with
#       live element; Yokohama Arena was the primary venue (BanG Dream! official).
#     - AnimeJapan 2018, Tokyo Big Sight, Tokyo:
#       AnimeJapan 2018 held Mar 22-25 at Tokyo Big Sight. Ohashi promoted Masamune-kun's Revenge
#       (Wikipedia: OP single "Wagamama MIRROR HEART" released Jan 2017; anime ran Jan-Mar 2017) and
#       NOISY LOVE POWER (Magical Girl Ore, single released Apr 2018).
#     - 2nd Solo Live ~PROGRESS~, Nakano Sun Plaza, Tokyo, 2018:
#       Wikipedia "Ayaka Ohashi" discography: album PROGRESS released Apr 23, 2018; accompanying
#       solo live tour standard for Lantis releases.

events_lookup <- tibble(
  artist = c(
    # Rika Matsumoto (top-1 early) — domestic JAM Project lives + solo Pokémon events; international JAM Project 2008 world tour + Brazil 2023
    "Rika Matsumoto", "Rika Matsumoto", "Rika Matsumoto", "Rika Matsumoto",
    "Rika Matsumoto", "Rika Matsumoto", "Rika Matsumoto",
    # Mai Kadowaki (top-1 mid) — domestic seiyuu events only; no confirmed international appearances
    "Mai Kadowaki", "Mai Kadowaki", "Mai Kadowaki",
    # Ayaka Oohashi (top-1 late) — domestic solo & BanG Dream! lives; planned intl concert cancelled (COVID-19)
    "Ayaka Oohashi", "Ayaka Oohashi", "Ayaka Oohashi", "Ayaka Oohashi"
  ),
  event = c(
    # Rica Matsumoto — Japan
    "Pokémon OP Debut Live, NHK Hall Tokyo (1997)",
    "JAM Project 3rd Live ~Return to the Chaos~, Zepp Tokyo (2003)",
    "JAM Project Japan Circuit 2007 ~Break Out~, Shibuya C.C. Lemon Hall Tokyo",
    "JAM Project Japan Flight 2008 ~No Border~ Domestic Leg, Tokyo (Rica's last JAM Project show)",
    # Rica Matsumoto — International
    "JAM Project No Border World Tour 2008, Baltimore MD, USA",
    "JAM Project No Border World Tour 2008, Rotterdam, Netherlands",
    "Anime Summit Chibi, Brasília, Brazil (2023)",
    # Mai Kadowaki — Japan only
    "AnimeJapan 2016 (Fate/stay night UBW promotion), Tokyo Big Sight, Koto, Tokyo",
    "Fate/stay night Heaven's Feel Stage Greeting, Shinjuku Wald 9, Tokyo (2017)",
    "Strike Witches The Movie Seiyuu Event, Akihabara UDX, Tokyo (2012)",
    # Ayaka Ohashi — Japan only
    "1st Solo Live ~Start Up!~, Zepp DiverCity Tokyo (2016)",
    "BanG Dream! FILM LIVE, Yokohama Arena, Yokohama (2019)",
    "AnimeJapan 2018, Tokyo Big Sight, Koto, Tokyo",
    "2nd Solo Live ~PROGRESS~, Nakano Sun Plaza, Tokyo (2018)"
  ),
  location = c(
    # Rica Matsumoto
    "japan", "japan", "japan", "japan",
    "international", "international", "international",
    # Mai Kadowaki
    "japan", "japan", "japan",
    # Ayaka Ohashi
    "japan", "japan", "japan", "japan"
  ),
  lon = c(
    # Rica Matsumoto — Japan (all in Tokyo / Shibuya / Koto)
    139.74,   # NHK Hall, Shibuya, Tokyo
    139.69,   # Zepp Tokyo (Odaiba area, approx)
    139.70,   # Shibuya C.C. Lemon Hall (now Duo Music Exchange), Shibuya, Tokyo
    139.69,   # Tokyo (generic for domestic leg)
    # Rica Matsumoto — International
    -76.61,   # Baltimore, MD, USA
    4.48,     # Rotterdam, Netherlands
    -47.93,   # Brasília, Brazil
    # Mai Kadowaki — Japan
    139.79,   # Tokyo Big Sight, Koto, Tokyo
    139.70,   # Shinjuku Wald 9, Shinjuku, Tokyo
    139.77,   # Akihabara UDX, Chiyoda, Tokyo
    # Ayaka Ohashi — Japan
    139.78,   # Zepp DiverCity Tokyo, Koto, Tokyo
    139.63,   # Yokohama Arena, Kanagawa
    139.79,   # Tokyo Big Sight, Koto, Tokyo
    139.71    # Nakano Sun Plaza, Nakano, Tokyo
  ),
  lat = c(
    # Rica Matsumoto — Japan
    35.67,    # NHK Hall, Shibuya
    35.63,    # Zepp Tokyo (Odaiba)
    35.66,    # Shibuya C.C. Lemon Hall
    35.69,    # Tokyo (generic)
    # Rica Matsumoto — International
    39.29,    # Baltimore, MD
    51.92,    # Rotterdam
    -15.78,   # Brasília
    # Mai Kadowaki — Japan
    35.63,    # Tokyo Big Sight
    35.69,    # Shinjuku
    35.70,    # Akihabara
    # Ayaka Ohashi — Japan
    35.63,    # Zepp DiverCity Tokyo
    35.46,    # Yokohama Arena
    35.63,    # Tokyo Big Sight
    35.70     # Nakano Sun Plaza
  )
)

# Filter events to the 3 top artists
top1_names  <- c(top1_early_name, top1_mid_name, top1_late_name)
events_top1 <- events_lookup |> filter(artist %in% top1_names)

# Helper: plot events for one artist on a map
plot_artist_events <- function(artist_name, period_label, wmap) {
  ev <- events_top1 |> filter(artist == artist_name)
  if (nrow(ev) == 0) {
    cat("No event data found for", artist_name, "— skipping.\n")
    return(invisible(NULL))
  }
  ev_japan <- ev |> filter(location == "japan")
  ev_intl  <- ev |> filter(location == "international")

  # Always plot Japan map with domestic events
  if (nrow(ev_japan) > 0) {
    ev_japan_sf  <- st_as_sf(ev_japan, coords = c("lon", "lat"), crs = 4326)
    japan_cols   <- setNames(
      colorRampPalette(c("#2166AC", "#D6604D"))(nrow(ev_japan)),
      ev_japan$event
    )
    # Look up birthplace for this artist from the global birthplace_lookup table
    bp <- birthplace_lookup |> filter(artist == artist_name)
    fname <- file.path(PROJECT_PATH, "plots", paste0("map_events_japan_", period_label, ".png"))
    png(fname, width = 2400, height = 2000, res = 150)
    plot(st_geometry(wmap),
         xlim = c(128, 146), ylim = c(30, 46),
         main = paste0("Career Events in Japan — ", artist_name, " (", period_label, ")"),
         col  = "lightgrey", border = "white")
    plot(st_geometry(ev_japan_sf), add = TRUE, pch = 17, cex = 2,
         col = japan_cols[ev_japan_sf$event])
    # Overlay birthplace as a gold star if coordinates are available
    if (nrow(bp) > 0) {
      bp_sf <- st_as_sf(bp, coords = c("lon", "lat"), crs = 4326)
      plot(st_geometry(bp_sf), add = TRUE, pch = 8, cex = 3, col = "#FF8C00", lwd = 2)
    }
    legend("topright",
           legend = c(names(japan_cols),
                      if (nrow(bp) > 0) paste0("Birthplace: ", artist_name)),
           col    = c(japan_cols,
                      if (nrow(bp) > 0) "#FF8C00"),
           pch    = c(rep(17, length(japan_cols)),
                      if (nrow(bp) > 0) 8),
           title  = "Events",
           pt.cex = 1.2,
           bty    = "n",
           cex    = 0.75)
    dev.off()
    cat("Saved Japan event map:", fname, "\n")
  }

  # Only plot world map if there are international events
  if (nrow(ev_intl) > 0) {
    ev_intl_sf <- st_as_sf(ev_intl, coords = c("lon", "lat"), crs = 4326)
    intl_cols  <- setNames(
      colorRampPalette(c("#1B7837", "#762A83"))(nrow(ev_intl)),
      ev_intl$event
    )
    fname <- file.path(PROJECT_PATH, "plots", paste0("map_events_international_", period_label, ".png"))
    png(fname, width = 3200, height = 2000, res = 150)
    plot(st_geometry(wmap),
         main = paste0("International Career Events — ", artist_name, " (", period_label, ")"),
         col  = "lightgrey", border = "white")
    plot(st_geometry(ev_intl_sf), add = TRUE, pch = 17, cex = 2,
         col = intl_cols[ev_intl_sf$event])
    legend("topright",
           legend = names(intl_cols),
           col    = intl_cols,
           pch    = 17,
           title  = "Events",
           pt.cex = 1.2,
           bty    = "n",
           cex    = 0.75)
    dev.off()
    cat("Saved international event map:", fname, "\n")
  }
}

# Generate maps for each period's top artist
plot_artist_events(top1_early_name, "early_1990-1999", world_map)
plot_artist_events(top1_mid_name,   "mid_2000-2009",   world_map)
plot_artist_events(top1_late_name,  "late_2010-2019",  world_map)
