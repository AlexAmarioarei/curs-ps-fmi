# Geometria hazardului | Probabilități și Statistică
# Informatică, anul II | Grupele 241, 243, 244
#
# Sursa se poate rula integral înainte de completarea funcțiilor.
# Folosiți R de bază. Pachetul shiny este necesar numai pentru interfață.
# Secțiunile de completat sunt marcate cu CERINȚA 3.3 și CERINȚA 4.3.
# Pentru a începe, rulați exemplele comentate de la sfârșitul scriptului.

senzori <- data.frame(id = 1:4, x = c(.8, .2, .2, .8), y = c(.8, .8, .2, .2))
planuri <- list(P1 = c(1L, 3L), P2 = c(2L, 4L), P3 = c(1L, 2L))
culori <- c(P1 = "#A31568", P2 = "#207987", P3 = "#6F52A0")

# 1. Geometria. Coordonatele pot fi scalari, vectori sau matrice compatibile.
accesibil <- function(x, y) {
  in_patrat <- x >= 0 & x <= 1 & y >= 0 & y <= 1
  obstacol <- x >= 1/3 & x <= 2/3 & y >= 1/3 & y <= 2/3
  in_patrat & !obstacol
}

# Inițializați desenul, apoi folosiți rect(), abline(), points() și text().
# Adăugați voi obstacolul, liniile, punctele, culorile și legenda.
panou <- function(titlu = "Regiunea de explorare") {
  plot(NA_real_, NA_real_, type = "n", xlim = c(0, 1), ylim = c(0, 1),
       asp = 1, xlab = "x", ylab = "y", main = titlu, bty = "n")
  rect(0, 0, 1, 1, border = "#554B53", lwd = 1.5)
  invisible(NULL)
}

# Pentru 3.1, conturul unui singur disc, adăugat pe harta deja desenată.
cerc <- function(j, r, culoare = "#A31568") {
  stopifnot(length(j) == 1L, j %in% senzori$id, length(r) == 1L,
            is.finite(r), r > 0, r <= 1/6)
  unghi <- seq(0, 2*pi, length.out = 361L)
  lines(senzori$x[j] + r*cos(unghi), senzori$y[j] + r*sin(unghi),
        col = culoare, lwd = 2)
  invisible(NULL)
}

# 2. Pentru densitate, funcția de mai jos evaluează NUMĂRĂTORUL lui g.
# Folosiți outer() pe o grilă, apoi împărțiți matricea la constanta
# de normare determinată la 2.1. image() acceptă zlim = c(minim, maxim).
numarator <- function(x, y, theta) {
  stopifnot(length(theta) == 1L, is.finite(theta), abs(theta) <= 1)
  (1 + theta*(2*x - 1)*(2*y - 1)) * accesibil(x, y)
}

# CERINȚA 3.3. Extindeți funcția la toate valorile lui theta.
# Argumentul theta poate fi un vector. Rezultatul trebuie să aibă
# lungimea lui theta. Alegeți o singură rază și un singur plan la un apel.
# Cazul uniform este implementat pentru a putea testa interfața imediat.
acoperire <- function(theta, r = .15, plan = "P1") {
  stopifnot(is.numeric(theta), length(theta) > 0L,
            all(is.finite(theta)), all(abs(theta) <= 1),
            length(r) == 1L, is.finite(r), r > 0, r <= 1/6,
            length(plan) == 1L, plan %in% names(planuri))
  id <- planuri[[plan]]
  aria_D <- 1 - (1/3)^2
  rezultat <- rep(NA_real_, length(theta))
  rezultat[theta == 0] <- length(id) * pi * r^2 / aria_D
  # De completat pentru theta diferit de zero.
  # 1. Citiți coordonatele centrelor din senzori[id, ].
  # 2. Pentru fiecare centru, grupați separat termenul constant și
  #    coeficientul lui theta, folosind calculul de la 3.2.
  # 3. Însumați contribuțiile senzorilor din plan, pentru fiecare theta.
  # 4. Verificați la theta = 0 și comparați P1(theta) cu P2(-theta).
  # Valorile NA semnalează exclusiv cazurile rămase de completat.
  rezultat
}

# CERINȚA 4.3. h poate fi un vector. s și f sunt scalari.
# Prima componentă oferă probabilitatea totală a unei alarme.
# Adăugați în listă componenta acoperit_dupa_alarma, folosind 4.2.
# Formula trebuie să funcționeze și la h = 0 și h = 1.
alarma <- function(h, s = .90, f = .05) {
  stopifnot(is.numeric(h), length(h) > 0L, all(is.finite(h)),
            all(h >= 0 & h <= 1), length(s) == 1L, length(f) == 1L,
            is.finite(s), is.finite(f), s > 0, s <= 1, f > 0, f <= 1)
  p <- s*h + f*(1 - h)
  list(prob_alarma = p)
}

# 5. Frecvențe cumulate pentru n misiuni independente, o citire pe misiune.
# Fiecare apel utilizează un eșantion nou. Pentru reproductibilitate
# apelați set.seed() o singură dată, înainte de seria de traiectorii.
traseu <- function(n = 5000L, p = .20) {
  stopifnot(length(n) == 1L, is.finite(n), n >= 1, n == floor(n),
            length(p) == 1L, is.finite(p), p >= 0, p <= 1)
  I <- rbinom(n, size = 1L, prob = p)
  data.frame(misiune = seq_len(n), alarma = I, frecventa = cumsum(I)/seq_len(n))
}

# Exemple independente. Eliminați semnul # de la începutul liniilor dorite.
# panou()
# points(senzori$x, senzori$y, pch = 19, col = culori["P1"])
# cerc(1, .15)
# accesibil(c(.1, .4, .8), c(.7, .6, .1))
#
# coord <- seq(0, 1, length.out = 151L)
# z <- outer(coord, coord, function(x, y) numarator(x, y, theta = .8))
# dim(z)
#
# acoperire(c(-.8, 0, .8), .15, "P1")  # NA până la completarea funcției
# alarma(.20)$prob_alarma
# set.seed(241)
# t1 <- traseu(n = 100L, p = .20)
# head(t1)
# plot(t1$misiune, t1$frecventa, type = "l", xlab = "n", ylab = "Frecvență")
#
# Repere pentru funcțiile R, cu alte valori numerice decât cele din enunț.
# dbinom(2, size = 8, prob = .3)  # P(K = 2)
# pbinom(2, size = 8, prob = .3)  # P(K <= 2)
# pbinom(2, size = 8, prob = .3, lower.tail = FALSE)  # P(K > 2)
# pnorm(1)    # funcția de repartiție normală standard în 1
# qnorm(.9)   # cuantila de ordin 0,9
#
# Pentru Shiny, încărcați acest script o singură dată, în afara serverului.
# Puteți folosi selectInput(), sliderInput(), renderPlot() și renderTable().
# Păstrați calculele comune într-o expresie reactive(). Folosiți un
# actionButton() pentru a cere un nou eșantion în aceleași condiții.
