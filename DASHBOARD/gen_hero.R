# Genere www/hero.svg (illustration originale, du brun au vert).
# Les accolades sont remplacees par des chevrons a la fin.
set.seed(4); W <- 1600; H <- 440; s <- character(0); a <- function(...) s <<- c(s, paste0(...))
a('{svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1600 440" preserveAspectRatio="xMidYMid slice"}{defs}')
g <- function(id, cols, offs, vert = FALSE) a('{linearGradient id="', id, '" x1="0" y1="0" x2="', if (vert) 0 else 1, '" y2="', if (vert) 1 else 0, '"}',
  paste0('{stop offset="', offs, '" stop-color="', cols, '"/}', collapse = ""), '{/linearGradient}')
g("sky", c("#5b4636", "#9a7b5c", "#cfe3d6", "#9fd0e6"), c(0, .35, .6, 1))
a('{linearGradient id="skyv" x1="0" y1="0" x2="0" y2="1"}{stop offset="0" stop-color="#ffffff" stop-opacity="0"/}{stop offset="1" stop-color="#fff6e0" stop-opacity="0.55"/}{/linearGradient}')
a('{radialGradient id="sun" cx="0.5" cy="0.5" r="0.5"}{stop offset="0" stop-color="#fff7d1"/}{stop offset="0.55" stop-color="#ffe08a" stop-opacity="0.9"/}{stop offset="1" stop-color="#ffe08a" stop-opacity="0"/}{/radialGradient}')
g("hillF", c("#3b3027", "#4d5a3a", "#1f6f4a"), c(0, .4, 1))
g("hillM", c("#5e4a3a", "#6f7f55", "#3f9468"), c(0, .45, 1))
g("hillB", c("#7d6652", "#93a37c", "#7cc29b"), c(0, .5, 1))
a('{filter id="blur"}{feGaussianBlur stdDeviation="6"/}{/filter}{/defs}')
a('{rect width="1600" height="440" fill="url(#sky)"/}{rect width="1600" height="440" fill="url(#skyv)"/}')
a('{circle cx="1230" cy="120" r="150" fill="url(#sun)"/}{circle cx="1230" cy="120" r="46" fill="#fff4c4"/}')
for (p in list(c(250, 200), c(305, 185), c(360, 215))) for (k in 0:6)
  a(sprintf('{circle cx="%.0f" cy="%.0f" r="%d" fill="#4a3f38" opacity="%.2f" filter="url(#blur)"/}',
            p[1] + k * 22 + runif(1, -6, 6), p[2] - k * 22, 18 + k * 9, 0.42 - k * 0.05))
colline <- function(base, amp, ph, fill, n = 40) {
  i <- 0:n; x <- round(i * W / n)
  y <- round(base + amp * sin(i / n * 6.28 * 1.3 + ph) + amp * .5 * sin(i / n * 6.28 * 3.1 + ph * 2))
  a('{path d="M0,', H, ' ', paste0('L', x, ',', y, collapse = ' '), ' L', W, ',', H, ' Z" fill="', fill, '"/}')
}
colline(300, 22, .3, "url(#hillB)")
a('{g fill="#2e2621"}{rect x="150" y="270" width="260" height="90"/}{rect x="240" y="200" width="20" height="80"/}',
  '{rect x="295" y="185" width="20" height="95"/}{rect x="350" y="215" width="18" height="65"/}',
  '{path d="M150,270 L185,245 L185,270 L220,245 L220,270 L255,245 L255,270 Z"/}',
  '{rect x="420" y="255" width="60" height="105"/}{circle cx="450" cy="255" r="30"/}{rect x="95" y="290" width="55" height="70"/}{/g}')
colline(335, 16, 1.7, "url(#hillM)")
for (i in 0:6) { x <- 980 + i * 42; y <- 352 - i * 1.5
  a(sprintf('{polygon points="%s,%s %s,%s %s,%s %s,%s" fill="#244a6b" stroke="#cfe6f5" stroke-width="1"/}',
            x, y, x + 34, y - 14, x + 38, y - 2, x + 4, y + 12)) }
eolienne <- function(x, base, h, ang, sc) {
  top <- base - h
  a(sprintf('{polygon points="%s,%s %s,%s %s,%s %s,%s" fill="#f4f7f5"/}', x - 3 * sc, base, x + 3 * sc, base, x + 1.4 * sc, top, x - 1.4 * sc, top))
  for (k in 0:2) { t <- (ang + k * 120) * pi / 180; L <- h * .48
    x2 <- x + L * cos(t); y2 <- top + L * sin(t); px <- -sin(t) * 5 * sc; py <- cos(t) * 5 * sc
    a(sprintf('{polygon points="%s,%s %.1f,%.1f %.1f,%.1f" fill="#ffffff"/}', x, top,
              x + px + (x2 - x) * .25, top + py + (y2 - top) * .25, x2, y2)) }
  a(sprintf('{circle cx="%s" cy="%s" r="%s" fill="#e6ece9"/}', x, top, 4 * sc))
}
eolienne(1080, 300, 120, -80, .8); eolienne(1180, 292, 150, -20, .9); eolienne(1300, 300, 190, 15, 1.1)
eolienne(1440, 288, 170, -55, 1); eolienne(1540, 300, 130, 40, .85)
colline(380, 12, 2.9, "url(#hillF)")
for (i in 0:17) a(sprintf('{circle cx="%.0f" cy="%.0f" r="%.0f" fill="#195c3c"/}',
                          1000 + i * 34 + runif(1, -8, 8), 382 + runif(1, -6, 6), runif(1, 10, 17)))
a('{/svg}')
dir.create("www", showWarnings = FALSE)
s <- chartr("{}", "<>", s)  # accolades = chevrons
writeLines(s, file.path("www", "hero.svg"))
