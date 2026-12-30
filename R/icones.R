# Icônes SVG partagées (style trait, minimalistes)

#' Retourne une icône SVG inline
#'
#' @param nom nom de l'icône ("menu", "home", "compass", "briefcase",
#'   "bar-chart", "euro", "trending-down", "balance", "activity", "layers", "leaf",
#'   "search", "x", "reset", "receipt", "map", "dashboard", "chevron-left",
#'   "chevron-right", et les pictogrammes des postes du budget : "users",
#'   "cart", "hand-heart", "percent", "dots", "landmark", "store", "key",
#'   "tools", "coins", "tag", "shield", "book", "ticket", "heart", "bus",
#'   "building", "arrow-in", "arrow-out", "download", "upload", "image", "list", "droplet", "info")
#' Espaces insécables de la typographie française (avant « ? ! ; : » et à
#' l'intérieur des guillemets), pour qu'un « ? » ne passe pas seul à la ligne
#' @param x texte (les autres objets sont rendus tels quels)
#' @keywords internal
espaces_insecables <- function(x) {
  if (!is.character(x)) return(x)
  x <- gsub(" ([?!;:\u00bb])", "\u00a0\\1", x, perl = TRUE)
  gsub("\u00ab ", "\u00ab\u00a0", x, perl = TRUE)
}

mbl_icon <- function(nom) {
  svg <- switch(
    nom,
    "chevron-left" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
      <path d="M14.5 6 8.5 12l6 6"/>
    </svg>',
    "chevron-right" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
      <path d="M9.5 6l6 6-6 6"/>
    </svg>',
    "menu" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round">
      <line x1="4" y1="7" x2="20" y2="7"/>
      <line x1="4" y1="12" x2="20" y2="12"/>
      <line x1="4" y1="17" x2="20" y2="17"/>
    </svg>',
    "home" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round" stroke-linecap="round">
      <path d="M4 11.5 12 4l8 7.5"/>
      <path d="M6 10v9a1 1 0 0 0 1 1h3v-5h4v5h3a1 1 0 0 0 1-1v-9"/>
    </svg>',
    "compass" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8">
      <circle cx="12" cy="12" r="9.5"/>
      <path d="M15.2 8.8 13.3 13.3 8.8 15.2 10.7 10.7Z" stroke-linejoin="round"/>
    </svg>',
    "briefcase" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8">
      <rect x="3" y="7.5" width="18" height="12" rx="2"/>
      <path d="M8.5 7.5V6a2 2 0 0 1 2-2h3a2 2 0 0 1 2 2v1.5" stroke-linecap="round"/>
      <path d="M3 12.5h18" stroke-linecap="round"/>
    </svg>',
    "bar-chart" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <line x1="6" y1="20" x2="6" y2="12"/>
      <line x1="12" y1="20" x2="12" y2="6"/>
      <line x1="18" y1="20" x2="18" y2="15"/>
    </svg>',
    "euro" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M17 7.5a6.5 6.5 0 1 0 0 9"/>
      <line x1="4" y1="10" x2="13" y2="10"/>
      <line x1="4" y1="14" x2="12" y2="14"/>
    </svg>',
    "trending-down" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <polyline points="4,7 10,13 14,9 20,16"/>
      <polyline points="14,16 20,16 20,10"/>
    </svg>',
    "balance" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <line x1="12" y1="4" x2="12" y2="20"/>
      <line x1="5" y1="8" x2="19" y2="8"/>
      <path d="M5 8 2.5 14a2.8 2.8 0 0 0 5 0Z"/>
      <path d="M19 8 16.5 14a2.8 2.8 0 0 0 5 0Z"/>
    </svg>',
    "activity" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <polyline points="3,12 8,12 10,6 14,18 16,12 21,12"/>
    </svg>',
    "layers" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <polygon points="12,3 21,8 12,13 3,8"/>
      <polyline points="3,12.5 12,17.5 21,12.5"/>
      <polyline points="3,16.5 12,21.5 21,16.5"/>
    </svg>',
    "locate" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 21s-6.5-5.6-6.5-11a6.5 6.5 0 0 1 13 0c0 5.4-6.5 11-6.5 11Z"/>
      <circle cx="12" cy="10" r="2.4"/>
    </svg>',
    "leaf" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M5 19c7 0 13-5 13-14-9 0-14 5-14 13 0 .5 0 1 .1 1.5Z"/>
      <path d="M5 19 15 9"/>
    </svg>',
    "search" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <circle cx="10.5" cy="10.5" r="6.5"/>
      <line x1="15.3" y1="15.3" x2="20.5" y2="20.5"/>
    </svg>',
    "x" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <line x1="5" y1="5" x2="19" y2="19"/>
      <line x1="19" y1="5" x2="5" y2="19"/>
    </svg>',
    "reset" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M4.5 12a7.5 7.5 0 1 1 2.3 5.4"/>
      <polyline points="4.5,17.5 4.5,12 10,12"/>
    </svg>',
    "receipt" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M6 3h12v18l-2.5-1.6L13 21l-2.5-1.6L8 21l-2-1.6Z"/>
      <line x1="9" y1="8" x2="15" y2="8"/>
      <line x1="9" y1="12" x2="15" y2="12"/>
    </svg>',
    "map" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <polygon points="3,6.5 9,4 15,6.5 21,4 21,17.5 15,20 9,17.5 3,20"/>
      <line x1="9" y1="4" x2="9" y2="17.5"/>
      <line x1="15" y1="6.5" x2="15" y2="20"/>
    </svg>',
    "dashboard" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <rect x="3.5" y="3.5" width="7" height="9" rx="1.5"/>
      <rect x="13.5" y="3.5" width="7" height="5" rx="1.5"/>
      <rect x="13.5" y="11.5" width="7" height="9" rx="1.5"/>
      <rect x="3.5" y="15.5" width="7" height="5" rx="1.5"/>
    </svg>',
    "info" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round">
      <circle cx="12" cy="12" r="9.5"/>
      <line x1="12" y1="11" x2="12" y2="16.5"/>
      <circle cx="12" cy="7.6" r="0.6" fill="currentColor"/>
    </svg>',
    "user" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <circle cx="12" cy="8" r="3.6"/><path d="M5 20c0-3.9 3.1-6.6 7-6.6s7 2.7 7 6.6"/>
    </svg>',
    "users" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <circle cx="9" cy="8" r="3.2"/><path d="M3.5 19.5c0-3.2 2.5-5.5 5.5-5.5s5.5 2.3 5.5 5.5"/><path d="M16 5.2a3 3 0 0 1 0 5.6"/><path d="M17.5 14.2c1.9.7 3 2.6 3 5.3"/>
    </svg>',
    "cart" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M3 4.5h2.2l2.1 10.2a1.5 1.5 0 0 0 1.5 1.2h8.3a1.5 1.5 0 0 0 1.5-1.1L20.5 8H6.1"/><circle cx="9.5" cy="19.5" r="1.3"/><circle cx="17" cy="19.5" r="1.3"/>
    </svg>',
    "hand-heart" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M3.5 14.5h3l3.6 1.6c.8.3 1.7.4 2.5.1l5.6-2a1.3 1.3 0 0 0-.8-2.5l-4.3 1.2"/><path d="M3.5 19.5h4.5l4 1.2 7.5-3.5"/><path d="M14.5 4.2c-.9-.9-2.4-.9-3.3 0-.9.9-.9 2.4 0 3.3L14.5 10.7l3.3-3.2c.9-.9.9-2.4 0-3.3-.9-.9-2.4-.9-3.3 0z"/>
    </svg>',
    "percent" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <line x1="18.5" y1="5.5" x2="5.5" y2="18.5"/><circle cx="7.5" cy="7.5" r="2.3"/><circle cx="16.5" cy="16.5" r="2.3"/>
    </svg>',
    "dots" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <circle cx="6" cy="12" r="1.3"/><circle cx="12" cy="12" r="1.3"/><circle cx="18" cy="12" r="1.3"/>
    </svg>',
    "landmark" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M3.5 9.5 12 4l8.5 5.5"/><line x1="4" y1="20" x2="20" y2="20"/><line x1="6.5" y1="10.5" x2="6.5" y2="17"/><line x1="10.2" y1="10.5" x2="10.2" y2="17"/><line x1="13.8" y1="10.5" x2="13.8" y2="17"/><line x1="17.5" y1="10.5" x2="17.5" y2="17"/>
    </svg>',
    "store" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M4 9.5 5.5 4.5h13L20 9.5"/><path d="M4 9.5c0 1.4 1.1 2.5 2.5 2.5S9 10.9 9 9.5c0 1.4 1.1 2.5 2.5 2.5h1c1.4 0 2.5-1.1 2.5-2.5 0 1.4 1.1 2.5 2.5 2.5S20 10.9 20 9.5"/><path d="M5.5 12v7.5h13V12"/><path d="M10 19.5v-4h4v4"/>
    </svg>',
    "key" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <circle cx="8" cy="15" r="3.8"/><path d="M10.8 12.3 19.5 3.5"/><path d="M16.5 6.5l2.5 2.5"/><path d="M14.5 8.5l2 2"/>
    </svg>',
    "tools" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M14.5 6.5a3.8 3.8 0 0 0 4.9 4.9l-8.8 8.8a2 2 0 0 1-2.8-2.8l8.8-8.8z"/><path d="M14.5 6.5 17 4l3 3-2.5 2.5"/><path d="M4 4l5 5"/><path d="M3.5 6.5l3-3"/>
    </svg>',
    "coins" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <ellipse cx="9" cy="7" rx="5" ry="2.3"/><path d="M4 7v4c0 1.3 2.2 2.3 5 2.3s5-1 5-2.3V7"/><path d="M10 15.6c.8 1.1 2.6 1.9 5 1.9 2.8 0 5-1 5-2.3v-4c0-1.2-2-2.2-4.6-2.3"/><path d="M10 15.6v2.4c0 1.3 2.2 2.3 5 2.3s5-1 5-2.3v-2.8"/>
    </svg>',
    "tag" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M3.5 12.2V4.5a1 1 0 0 1 1-1h7.7l8.3 8.3a1.5 1.5 0 0 1 0 2.1l-6.3 6.3a1.5 1.5 0 0 1-2.1 0z"/><circle cx="8" cy="8" r="1.4"/>
    </svg>',
    "shield" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 3.5 19 6v5.5c0 4.3-3 7.6-7 9-4-1.4-7-4.7-7-9V6z"/><path d="M9 12l2 2 4-4"/>
    </svg>',
    "book" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M4 5.5c2.5-1 5.5-1 8 .8 2.5-1.8 5.5-1.8 8-.8v13c-2.5-1-5.5-1-8 .8-2.5-1.8-5.5-1.8-8-.8z"/><line x1="12" y1="6.3" x2="12" y2="19.3"/>
    </svg>',
    "ticket" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M3.5 8.5V6a1 1 0 0 1 1-1h15a1 1 0 0 1 1 1v2.5a2.5 2.5 0 0 0 0 5V16a1 1 0 0 1-1 1h-15a1 1 0 0 1-1-1v-2.5a2.5 2.5 0 0 0 0-5z"/><line x1="14" y1="5" x2="14" y2="17" stroke-dasharray="2 2"/>
    </svg>',
    "heart" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 20s-7.5-4.6-7.5-10.2A4.3 4.3 0 0 1 12 7.2a4.3 4.3 0 0 1 7.5 2.6C19.5 15.4 12 20 12 20z"/>
    </svg>',
    "bus" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <rect x="5" y="3.5" width="14" height="14" rx="2.5"/><line x1="5" y1="11.5" x2="19" y2="11.5"/><line x1="5" y1="7.5" x2="19" y2="7.5"/><circle cx="8.5" cy="14.5" r=".9"/><circle cx="15.5" cy="14.5" r=".9"/><path d="M7.5 17.5v2.5M16.5 17.5v2.5"/>
    </svg>',
    "building" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <rect x="5" y="3.5" width="14" height="17" rx="1.5"/><path d="M9 7.5h1.5M13.5 7.5H15M9 11h1.5M13.5 11H15M9 14.5h1.5M13.5 14.5H15"/><path d="M10.5 20.5v-3h3v3"/>
    </svg>',
    "arrow-in" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 4v11"/><path d="M7.5 10.5 12 15l4.5-4.5"/><path d="M4.5 15.5v3a1.5 1.5 0 0 0 1.5 1.5h12a1.5 1.5 0 0 0 1.5-1.5v-3"/>
    </svg>',
    "arrow-out" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 15V4"/><path d="M7.5 8.5 12 4l4.5 4.5"/><path d="M4.5 15.5v3a1.5 1.5 0 0 0 1.5 1.5h12a1.5 1.5 0 0 0 1.5-1.5v-3"/>
    </svg>',
    "calendar" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <rect x="4" y="5.5" width="16" height="14.5" rx="2.5"/><path d="M4 10h16M8.5 3.5v4M15.5 3.5v4"/>
    </svg>',
    "sliders" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M4 7h9M17 7h3M4 17h3M11 17h9"/><circle cx="15" cy="7" r="2"/><circle cx="9" cy="17" r="2"/>
    </svg>',
    "help" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M8.6 8.6a3.4 3.4 0 0 1 6.7.9c0 2.3-3.3 2.9-3.3 5"/><circle cx="12" cy="18.6" r="0.6" fill="currentColor"/>
    </svg>',
    "download" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 4v11"/><path d="M7.5 10.5 12 15l4.5-4.5"/><path d="M5 19.5h14"/>
    </svg>',
    "upload" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 15V4"/><path d="M7.5 8.5 12 4l4.5 4.5"/><path d="M5 19.5h14"/>
    </svg>',
    "image" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <rect x="3.5" y="5" width="17" height="14" rx="2.5"/><circle cx="9" cy="10" r="1.6"/><path d="m20.5 16-4.8-4.8L7 19"/>
    </svg>',
    "droplet" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 3.5s-6 6.6-6 10.8a6 6 0 0 0 12 0C18 10.1 12 3.5 12 3.5z"/><path d="M9 14.5a3 3 0 0 0 3 3"/>
    </svg>',
    "list" = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
      <path d="M9 6.5h11M9 12h11M9 17.5h11"/><circle cx="4.8" cy="6.5" r="1"/><circle cx="4.8" cy="12" r="1"/><circle cx="4.8" cy="17.5" r="1"/>
    </svg>',
    stop("Icône inconnue : ", nom)
  )
  shiny::HTML(svg)
}
