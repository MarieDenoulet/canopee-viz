# ==============================================================================
# CANOPEE
#
# Fonts required (regular and/or bold):
#   Bricolage Grotesque, Fira Sans, Caveat, DM Mono, Font Awesome 7 Brands
# Install static versions not variable, for the wordcloud (boxes around letters)
# ==============================================================================


# --- 1. Packages --------------------------------------------------------------

library(tidyverse)
library(glue)
library(ggwordcloud)
library(ggtext)
library(ggfx)
library(systemfonts)
library(png)
library(jpeg)
library(ragg)

seed <- 123
set.seed(seed)


# --- 2. Word lists ------------------------------------------------------------

# Theme words from the 8 TES workshops (repeated to fill the canopy foliage)
theme_words <- c(
    # R1 - Reducing the footprint of research projects
    "recherche", "empreinte", "projets", "durabilité", "sobriété",
    "ressources", "biodiversité", "impact", "étudier", "réfléchir",
    # R2 - Integrating TES in personnel/project evaluation
    "évaluation", "ensemble", "reconnaissance", "engagement", "investissement",
    "valorisation", "genre", "parité", "carrière", "vulgarisation",
    # I1 - Sharing equipment/materials
    "mutualisation", "équipements", "matériel", "plateforme",
    "communauté", "prêt", "inventaire", "scientifique", "tri", "don",
    # I2 - Facilitating access to scientific knowledge
    "science ouverte", "connaissance", "accès", "données", "soin", "santé",
    "transparence", "diffusion", "publication", "partage", "progresser",
    # E1 - Eco-design of experiments
    "éco-conception", "expériences", "protocoles", "consommables",
    "réactifs", "optimisation", "alternative", "avancer",
    # E2 - Reducing the carbon footprint of travel
    "mobilité", "carbone", "déplacements", "train", "vélo", "vivant",
    "visioconférence", "congrès", "trajets", "améliorer", "sobre",
    # S1 - Training personnel on TES issues
    "formation", "enjeux", "transition", "sensibilisation", "levier",
    "compétences", "ateliers", "pédagogie", "culture", "évolution",
    # S2 - Creating conviviality, discovering other professions
    "convivialité", "métiers", "collectif", "rencontres", "pas", "voix",
    "lien", "bienveillance", "entraide", "cohésion", "construire", "co-construire"
)

# Felt words collected from participants after the workshops (kept as-is)
felt_words <- c(
    "Action", "Partage +++", "Efficacité", "Collaboration",
    "Puissance du collectif", "Échanger", "Changements !", "Agréable",
    "Coopération", "Rassurant", "Enrichissant", "Bien organisé",
    "CANOPÉE", "Echanges", "Dynamique", "Utile",
    "Echange inspirant", "Inspirant", "Echanges", "Convivialité",
    "Enrichissant", "Inspirant", "Réflexion", "Accomplie",
    "Actions", "Rencontres", "Militant·e !"
)


# --- 3. Colors & fonts --------------------------------------------------------

col_blue <- "#64C3D2"
col_green <- "#78B94F"
col_camel <- "#D6B07A"
col_light <- "#CEEEF4"
col_background <- "#10180D"

trunk_alpha <- 0.9

# Font families
font_body <- "Fira Sans"
font_title <- "Bricolage Grotesque"
font_sign <- "Caveat"
font_mono <- "DM Mono"
font_icons <- "Font Awesome 7 Brands"


# --- 4. Text content ----------------------------------------------------------

title_text <- paste0(
    "<span style='font-size:11pt; font-family:\"", font_body, "\"; color:", col_light, ";'>",
    "18 juin 2026",
    "</span>",
    "<span style='font-size:6pt;'><br></span>",
    "<b style='font-size:26pt; font-family:\"", font_title, "\"; color:", col_green, ";'>",
    "Du CRCI<sup>2</sup>NA vers CANOPE",
    "</b>"
)

subtitle_text <- "Le centre s'engage dans sa transition écologique et sociétale."

annot_text <- paste0(
    "Les mots les plus visibles sont les ressentis<br>",
    "exprimés par les participant·e·s à l'issue des<br>",
    "ateliers de co-construction de fiches actions<br>",
    "pour la transition écologique et sociétale.<br>",
    "Ils émergent d'un feuillage de mots-clés<br>",
    "thématiques abordés durant ces ateliers."
)

bottom_text <- "32 participant\u00B7e\u00B7s \u00B7 8 facilitateur\u00B7ice\u00B7s \u00B7 8 ateliers : 12 fiches actions produites"

icon_gh <- "&#xf09b;"
caption_text <- glue(
    "<span style='font-family:{font_sign}; font-size:11pt;'>Marie Denoulet</span>",
    "<br>",
    "<span style='font-family:\"{font_icons}\"; font-size:7pt;'>{icon_gh}</span>",
    " <span style='font-family:\"{font_mono}\"; font-size:7pt;'>MarieDenoulet</span>",
    "<br>",
    "<span style='font-family:\"{font_body}\"; font-size:6pt;'>Photo : Josh Pigford, Unsplash</span>"
)


# --- 5. Data wrangling --------------------------------------------------------

n_repetitions <- 24

# Theme words: many small instances forming the foliage texture
theme_df <- tibble(word = rep(theme_words, times = n_repetitions)) |>
    mutate(
        category = "theme",
        weight   = rgamma(n(), shape = 0.3, rate = 1.6)
    )

# Felt words: larger, prominent
felt_df <- tibble(word = felt_words) |>
    mutate(
        category = "felt",
        weight   = 3 + rgamma(n(), shape = 10, rate = 0.9)
    )

# Combined dataframe: felt words first so they're placed first (largest)
wordcloud_df <- bind_rows(felt_df, theme_df) |>
    mutate(
        weight = if_else(word == "CANOPÉE", max(weight) * 1.6, weight),
        overlay_color = if_else(category == "felt", col_light, NA_character_),
        overlay_alpha = if_else(category == "felt", 0.55, 0),
        angle = if_else(
            category == "theme",
            sample(c(0, 90), n(), replace = TRUE, prob = c(0.7, 0.3)),
            0
        )
    ) |>
    arrange(desc(weight))


# --- 6. Mask & contour --------------------------------------------------------

canopy_mask <- readPNG("images/canopy_mask_8x6.png")

extract_contour <- function(mask) {
    alpha  <- mask[,,4]
    h      <- nrow(alpha)
    w      <- ncol(alpha)
    rows   <- which(rowSums(alpha > 0) > 0)
    cols   <- which(colSums(alpha > 0) > 0)

    bottom_row <- apply(alpha, 2, function(col) {
        opaque <- which(col > 0)
        if (length(opaque) == 0) return(NA)
        max(opaque)
    })

    cdf <- tibble(
        x_frac = seq(0, 1, length.out = w),
        y_plot = 1 - bottom_row / h
    ) |> filter(!is.na(y_plot))

    list(
        bottom    = 1 - max(rows) / h,
        top       = 1 - min(rows) / h,
        left      = min(cols) / w,
        right     = max(cols) / w,
        bottom_at = approxfun(cdf$x_frac, cdf$y_plot, rule = 2)
    )
}

contour <- extract_contour(canopy_mask)

canopy_bottom <- contour$bottom
canopy_top <- contour$top
canopy_left <- contour$left
canopy_right <- contour$right
canopy_bottom_at <- contour$bottom_at


# --- 7. Foliage image ---------------------------------------------------------

foliage_img <- readJPEG("images/josh-pigford-RJdt6wGw4wk-unsplash.jpg")


# --- 8. Trunk data ------------------------------------------------------------

min_spacing <- 0.01

contour_blend <- 0.5 # 0 = fully flat, 1 = fully follows contour

trunk_df <- tibble(
    workshop = factor(rep(1:8, each = 5)),
    role = rep(c(rep("participant", 4), "facilitator"), 8),
    group_idx = rep(1:8, each = 5),
    person_idx = rep(1:5, 8)
) |>
    # Randomize facilitator position within each group
    group_by(group_idx) |>
    mutate(role = sample(role)) |>
    ungroup() |>
    mutate(
        # Spread groups across canopy width, regular spacing within groups
        x_center = canopy_left + (group_idx - 0.5) / 8 * (canopy_right - canopy_left),
        x_offset = (person_idx - 3) * min_spacing,
        x = x_center + x_offset + runif(n(), -0.003, 0.003),
        # Top follows the mask bottom contour
        y_top = canopy_bottom_at(x),

        # 1 - Bottom aligned
        #y_base = min(canopy_bottom_at(x)) - 0.08,

        # 2 - Bottom variable random
        #y_base = min(canopy_bottom_at(x)) - runif(n(), 0.06, 0.08),

        # 3 - Bottom variable same pattern
        #y_base = canopy_bottom_at(x) - 0.08,

        # 4 - Bottom variable approx same pattern + variability
        y_base = {
            flat_base <- min(canopy_bottom_at(x))
            contour_base <- canopy_bottom_at(x)
            flat_base + contour_blend * (contour_base - flat_base) - runif(n(), 0.06, 0.08)
        },

        # Appearance
        trunk_color = if_else(role == "facilitator", col_green, col_camel)
    )


# --- 9. Plot ------------------------------------------------------------------

p <- wordcloud_df |>
    ggplot(aes(label = word, size = weight, color = color, angle = angle)) +

    # Layer 1: all words in white, ggfx image fill
    ggfx::as_reference(
        geom_text_wordcloud_area(
            mask = canopy_mask, rm_outside = TRUE,
            grid_size = 1, grid_margin = 0.2,
            colour = "white", fontface = "bold",
            family = font_title, seed = seed
        ),
        id = "canopy_text"
    ) +

    # Layer 2: foliage photo clipped to text shapes
    ggfx::with_mask(
        annotation_raster(foliage_img,
                          xmin = -Inf, ymin = -Inf, xmax = Inf, ymax = Inf),
        mask = ggfx::ch_alpha("canopy_text")
    ) +

    # Layer 3: semi-transparent overlay on felt words only
    geom_text_wordcloud_area(
        aes(colour = overlay_color, alpha = overlay_alpha),
        mask = canopy_mask, rm_outside = TRUE,
        grid_size = 1, grid_margin = 0.2,
        fontface = "bold", family = font_title, seed = seed
    ) +

    # Participant trunks
    geom_segment(
        data = trunk_df |> filter(role == "participant"),
        aes(x = x, xend = x, y = y_base, yend = y_top,
            colour = trunk_color, alpha = trunk_alpha),
        linewidth = 0.6, lineend = "round",
        inherit.aes = FALSE, show.legend = FALSE
    ) +

    # Facilitator trunks
    geom_segment(
        data = trunk_df |> filter(role == "facilitator"),
        aes(x = x, xend = x, y = y_base, yend = y_top,
            colour = trunk_color, alpha = trunk_alpha),
        linewidth = 0.6, lineend = "round",
        inherit.aes = FALSE, show.legend = FALSE
    ) +

    # Coordinates & scales
    coord_fixed(ratio = 6/8, xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    scale_color_identity() +
    scale_alpha_identity() +
    scale_size_area(max_size = 22) +
    theme_void() +
    theme(
        plot.background  = element_rect(fill = col_background, colour = NA),
        panel.background = element_rect(fill = col_background, colour = NA)
    )


# --- 10. Annotations ----------------------------------------------------------

y_legend <- 0.16

p <- p +
    # Legend: participant line + label
    annotate("segment",
             x = 0.375, xend = 0.385, y = y_legend, yend = y_legend,
             colour = col_camel, linewidth = 1, lineend = "round"
    ) +
    annotate("text",
             x = 0.395, y = y_legend, label = "participant\u00B7e\u00B7s",
             colour = col_light, size = 3, hjust = 0, family = font_body
    ) +
    # Legend: facilitator line + label
    annotate("segment",
             x = 0.505, xend = 0.515, y = y_legend, yend = y_legend,
             colour = col_green, linewidth = 1, lineend = "round"
    ) +
    annotate("text",
             x = 0.525, y = y_legend, label = "facilitateur\u00B7ice\u00B7s",
             colour = col_light, size = 3, hjust = 0, family = font_body
    ) +
    # Additional annotations line (centered)
    annotate("text",
             x = 0.5, y = 0.12,
             label = bottom_text,
             colour = col_light, size = 3, hjust = 0.5, family = font_body
    ) +
    # Explanatory annotation (top left, inside panel)
    annotate("richtext",
             x = canopy_left, y = 0.92,
             label = annot_text,
             colour = col_light, size = 3,
             hjust = 0, vjust = 1,
             family = font_body, lineheight = 1.25,
             fill = NA, label.colour = NA,
             label.padding = unit(0, "pt")
    )


# --- 11. Title & caption ------------------------------------------------------

p <- p +
    labs(title = title_text, subtitle = subtitle_text, caption = caption_text) +
    theme(
        plot.title.position = "plot",
        plot.title = element_markdown(
            lineheight = 2.4,
            margin = margin(t = 24, l = 30, b = 2)
        ),
        plot.subtitle = element_markdown(
            colour = col_light, size = rel(1.2),
            family = font_body,
            margin = margin(t = 8, l = 30)
        ),
        plot.caption = element_markdown(
            colour = col_light, size = 9,
            hjust = 1, lineheight = 1.25,
            family = font_sign,
            margin = margin(b = 16, r = 24, t = 6)
        )
    )


# --- 12. Export ----------------------------------------------------------------

ggsave(
    file.path(here::here("temp_plots", paste0(
        "Canopee-", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png"
    ))),
    plot = p,
    device = ragg::agg_png,
    width  = 8,
    height = 8,
    dpi = 400,    #  150 for tests / 400 for final
    bg = col_background
)
