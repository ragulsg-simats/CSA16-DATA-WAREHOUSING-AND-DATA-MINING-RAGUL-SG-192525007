p_good <- 0.45
p_bad <- 0.55
cost <- 2

expand_good <- 7 - cost
expand_bad <- 3 - cost

no_expand_good <- 4
no_expand_bad <- 1.5

emv_expand <- p_good * expand_good + p_bad * expand_bad
emv_no_expand <- p_good * no_expand_good + p_bad * no_expand_bad

difference <- emv_expand - emv_no_expand

decision <- ifelse(emv_expand > emv_no_expand,
                   "Expand the Factory", "Do Not Expand")

cat("EMV of Expansion: $", emv_expand, "Million\n")
cat("EMV of No Expansion: $", emv_no_expand, "Million\n")
cat("Additional Expected Profit: $", difference, "Million\n")
cat("Best Decision:", decision, "\n")

par(mar = c(0, 0, 0, 0), bg = "white", family = "sans")

plot.new()
plot.window(xlim = c(0, 100), ylim = c(0, 100),
            xaxs = "i", yaxs = "i")

box_node <- function(x, y, w, h, label, fill,
                     colour = "#1E293B", size = 1) {
  rect(x-w/2, y-h/2, x+w/2, y+h/2,
       col = fill, border = "#64748B", lwd = 1.4)
  
  lines <- strsplit(label, "\n")[[1]]
  fit <- min(size, (w-2) / max(strwidth(lines, cex = 1)),
             (h-2) / (length(lines) * strheight("M", cex = 1) * 1.5))
  
  text(x, y, label, cex = fit, col = colour)
}

connect <- function(x1, y1, x2, y2, colour = "#475569") {
  arrows(x1, y1, x2, y2,
         length = 0.08, lwd = 1.6, col = colour)
}

text(50, 96, "FACTORY EXPANSION DECISION ANALYSIS",
     font = 2, cex = 1.4, col = "#172554")

text(50, 92, "Decision Tree Using Expected Monetary Value",
     cex = 0.9, col = "#64748B")

box_node(50, 82, 36, 10,
         "Factory Expansion Decision",
         "#1E3A8A", "white", 1.1)

connect(50, 77, 25, 72)
connect(50, 77, 75, 72)

box_node(25, 66, 38, 12,
         "EXPAND\nInvestment: $2 Million",
         "#BFDBFE")

box_node(75, 66, 38, 12,
         "DO NOT EXPAND\nInvestment: $0",
         "#E9D5FF")

connect(25, 60, 13, 49, "#16A34A")
connect(25, 60, 37, 49, "#DC2626")
connect(75, 60, 63, 49, "#16A34A")
connect(75, 60, 87, 49, "#DC2626")

text(c(15, 35, 65, 85), 56,
     c("45%", "55%", "45%", "55%"),
     font = 2, cex = 0.8,
     col = c("#15803D", "#B91C1C",
             "#15803D", "#B91C1C"))

box_node(13, 39, 22, 20,
         "GOOD ECONOMY\nProbability: 45%\nRevenue: $7M\nCost: $2M\nNet Payoff: $5M",
         "#DCFCE7")

box_node(37, 39, 22, 20,
         "BAD ECONOMY\nProbability: 55%\nRevenue: $3M\nCost: $2M\nNet Payoff: $1M",
         "#FEE2E2")

box_node(63, 39, 22, 20,
         "GOOD ECONOMY\nProbability: 45%\nRevenue: $4M\nCost: $0\nNet Payoff: $4M",
         "#DCFCE7")

box_node(87, 39, 22, 20,
         "BAD ECONOMY\nProbability: 55%\nRevenue: $1.5M\nCost: $0\nNet Payoff: $1.5M",
         "#FEE2E2")

box_node(25, 20, 46, 14,
         paste0("EMV OF EXPANSION\n",
                "(0.45 x 5) + (0.55 x 1)\n",
                "$", emv_expand, " Million"),
         "#1D4ED8", "white")

box_node(75, 20, 46, 14,
         paste0("EMV OF NO EXPANSION\n",
                "(0.45 x 4) + (0.55 x 1.5)\n",
                "$", emv_no_expand, " Million"),
         "#7E22CE", "white")

box_node(50, 6, 80, 10,
         paste0("BEST DECISION: ", toupper(decision),
                "\nAdditional Expected Profit: $",
                format(difference * 1000000, big.mark = ",")),
         "#FEF3C7", "#92400E")