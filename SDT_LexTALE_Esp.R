setwd('') #update to personal path
dat <- read.csv("dat.csv")
dat <- dat[, -1]#removes the ID column

#descriptives
library(jmv)
desc <- descriptives(dat, skew= F, kurt = F, desc = "rows")
desc


library(mirt)
mod1 = mirt(dat, 1)
res <- residuals(mod1, type = "Q3", suppress = .15)

rasch_mod <- "f = 1 - 90"
rasch_fit <- mirt(data = dat, model = rasch_mod, itemtype = "Rasch", SE = TRUE)
#M2(rasch_fit)
itemfit(rasch_fit, empirical.plot = 5)
item_fit <- itemfit(rasch_fit)
print(item_fit)

# Item difficulty (proportion correct per item)
item_difficulty <- colMeans(dat)
summary(item_difficulty)
hist(item_difficulty,
     main = "Item Difficulty Distribution",
     xlab = "Proportion Correct",
     col = "lightgray", border = "white")
# Total score per person
person_scores <- rowSums(dat)
summary(person_scores)
hist(person_scores,
     main = "Distribution of Total Scores",
     xlab = "Total Score",
     col = "lightgray", border = "white")

# Extract and summarize Rasch ability estimates
theta <- fscores(rasch_fit)
summary(theta)
hist(theta,
     main = "Distribution of Rasch Ability Estimates",
     xlab = expression(theta),
     col = "lightgray", border = "white")

pfit <- personfit(rasch_fit)
summary(pfit)

item_fit <- itemfit(rasch_fit, fit_stats = "infit")
names(item_fit)
print(item_fit)

# Flag misfitting items
misfitting_items <- subset(item_fit, outfit > 1.3 | outfit < 0.7 |
                             infit > 1.3 | infit < 0.7)
print(misfitting_items)
nrow(misfitting_items)
pfit=personfit(rasch_fit)
plot(pfit$infit)
hist(pfit$Zh, xlab = "Zh Statistic", main = "")
abline(v = -2, lwd = 2, lty = 2)
p_misfits <- subset(pfit, Zh < -2)
rownames(p_misfits)

png("wright_map.png", width = 800, height = 1000, res = 150)
par(mar = c(5, 5, 4, 2))
plot(density(theta),
     main = "Person Ability and Item Difficulty Distribution",
     xlab = "Logit Scale",
     xlim = range(c(theta, item_difficulty)),
     col = "black", lwd = 2)
rug(item_difficulty, col = "red", lwd = 2, ticksize = 0.05)
rug(theta, col = "gray", ticksize = 0.03)
legend("topright",
       legend = c("Person Ability (θ)", "Item Difficulty (b)"),
       col = c("black", "red"),
       lwd = 2)
dev.off()

library(lattice)

# Set lattice theme with larger text
my_theme <- trellis.par.get()
my_theme$axis.text$cex <- 2.5
my_theme$par.xlab.text$cex <- 2.5
my_theme$par.ylab.text$cex <- 2.5
my_theme$par.main.text$cex <- 2.5
trellis.par.set(my_theme)

# Now plot
png("icc_plaudir.png", width = 800, height = 600, res = 150)
itemfit(rasch_fit, empirical.plot = 62)
dev.off()

# SDT
# Signal Detection Theory is a framework that decomposes task performance into
# sensitivity to the signal and response bias, allowing discrimination ability to be distinguished from decision strategy.
# SDT tells you whether people are truly good at telling words from non-words,
#or whether their performance is driven by response strategy.

# Person-level SDT
# Treat each person as the “decision-maker”
# Measures: d′ and criterion for each person
# Tells you who is good at discriminating, and who is biased
# Item-level SDT
# Treat each item as the “stimulus” being evaluated across people
# Measures: how easy the item is to detect correctly and whether people tend to misclassify it
# Tells you which words or non-words are inherently easier or harder

# Person-level SDT
# It separates performance into two independent components:

# Sensitivity (d′)
# How well someone can actually tell the difference

# Response bias (criterion)
# How willing someone is to say “yes” (e.g., “this is a word”)

# In many tasks, accuracy alone is ambiguous.
# A person can be:
#Accurate because they truly discriminate well
# Accurate because they use a biased strategy
# Inaccurate because of poor discrimination
# Inaccurate because of extreme caution
# SDT tells these apart.

#
# | True stimulus | Correct?  | SDT category          |
#   | ------------- | --------- | --------------------- |
#   | Word          | Correct   | **Hit**               |
#   | Word          | Incorrect | **Miss**              |
#   | Non-word      | Correct   | **Correct rejection** |
#   | Non-word      | Incorrect | **False alarm**       |


  # STEP 1: Item truth vector
  # length = 90
  # TRUE = real word, FALSE = non-word

  ## key for whether the item is a word or not a word (non-word)
key <- read.csv("LextaleEsp_WordList_TrueorFalse.csv", header = TRUE)

item_is_word <- key$Word

# STEP 2: SDT function
compute_sdt_correctness <- function(dat, item_is_word) {

  n_person <- nrow(dat)

  results <- data.frame(
    id = 1:n_person,
    hits = NA,
    misses = NA,
    false_alarms = NA,
    correct_rejections = NA,
    hit_rate = NA,
    fa_rate = NA,
    d_prime = NA,
    criterion = NA
  )

  n_word    <- sum(item_is_word)
  n_nonword <- sum(!item_is_word)

  for (i in 1:n_person) {

    r <- dat[i, ]

    # SDT counts
    hits  <- sum(r[item_is_word]  == 1)
    miss  <- sum(r[item_is_word]  == 0)

    cr    <- sum(r[!item_is_word] == 1)
    fa    <- sum(r[!item_is_word] == 0)

    # log–linear correction
    hit_rate <- (hits + 0.5) / (n_word + 1)
    fa_rate  <- (fa   + 0.5) / (n_nonword + 1)

    d_prime  <- qnorm(hit_rate) - qnorm(fa_rate)
    criterion <- -0.5 * (qnorm(hit_rate) + qnorm(fa_rate))

    results[i, ] <- list(
      i, hits, miss, fa, cr,
      hit_rate, fa_rate,
      d_prime, criterion
    )
  }

  results
}


# STEP 3: Run SDT
sdt_results <- compute_sdt_correctness(dat, item_is_word)
head(sdt_results)
summary(sdt_results)

apply(sdt_results[, c("hits", "misses", "false_alarms", "correct_rejections",
                      "hit_rate", "fa_rate", "d_prime", "criterion")], 2, sd)

dev.off() # reset the graphics device
par(mfrow = c(1,2), cex = 1.5, mar = c(5, 5, 4, 2))
hist(sdt_results$d_prime,
     main = "Distribution of d'",
     xlab = "d'",
     col = "lightgray",
     border = "white",
     xlim = c(-1, 2),
     ylim = c(0, 25))

hist(sdt_results$criterion,
     main = "Distribution of Criterion",
     xlab = "Criterion (c)",
     col = "lightgray",
     border = "white",
     xlim = c(-2, 1),
     ylim = c(0, 25))
# # | Column               | Meaning                                          |
# | -------------------- | ------------------------------------------------ |
#   | `hits`               | Correct responses to **word** items              |
#   | `misses`             | Incorrect responses to **word** items            |
#   | `false_alarms`       | Incorrect responses to **non-word** items        |
#   | `correct_rejections` | Correct responses to **non-word** items          |
#   | `hit_rate`           | Probability of correctly identifying words: close to 1 → good word recognition       |
#   | `fa_rate`            | Probability of incorrectly identifying non-words: close to 0 → good non-word rejection |
#   | `d_prime`            | **Discrimination ability**: d′ measures how well a person can distinguish words from non-words, independent of response bias.                     |
#   | `criterion`          | **Response bias**                                |
#
#   # Sensitivity (d′)
#   #How separable “word” and “non-word” are for the person
#   #High d′ → clear mental distinction
#   #Low d′ → guessing / confusion
#
#   | d′ value | Interpretation               |
#   | -------- | ---------------------------- |
#   | ≈ 0      | No discrimination (guessing) |
#   | 0.5      | Poor                         |
#   | 1.0      | Moderate                     |
#   | 2.0      | Good                         |
#   | ≥ 3.0    | Very strong                  |
#
#   # Response bias (criterion, c)
#   #Decision strategy, not ability
#   #c > 0 → conservative (reluctant to say “word”)
#   #c < 0 → liberal (easy to say “word”)
#   #c ≈ 0 → unbiased
#
#   | Criterion | Interpretation                         |
#   | --------- | -------------------------------------- |
#   | > 0       | Conservative (reluctant to say “word”) |
#   | = 0       | Unbiased                               |
#   | < 0       | Liberal (easy to say “word”)           |
#
#   | Pattern           | Interpretation                        |
#   | ----------------- | ------------------------------------- |
#   | High d′, c ≈ 0    | Good discrimination, neutral strategy |
#   | High d′, c < 0    | Good discrimination, liberal          |
#   | Low d′, c > 0     | Poor discrimination, conservative     |
#   | Low d′, extreme c | Strategy-driven responding            |
#

  # STEP 4: Inspect distributions
summary(sdt_results$d_prime)
summary(sdt_results$criterion)

hist(sdt_results$d_prime,
     main = "Distribution of d′",
     xlab = "d′")

hist(sdt_results$criterion,
     main = "Distribution of criterion",
     xlab = "criterion")

# STEP 5: Relate SDT to Rasch ability (θ)
theta <- fscores(rasch_fit)[,1]

cor(sdt_results$d_prime, theta, use = "pairwise.complete.obs")
cor(sdt_results$criterion, theta, use = "pairwise.complete.obs")

plot(theta, sdt_results$d_prime,
     xlab = "Rasch θ",
     ylab = "d′",
     main = "Discrimination vs IRT Ability")

plot(theta, sdt_results$criterion,
     xlab = "Rasch θ",
     ylab = "Criterion",
     main = "Response Bias vs IRT Ability")

# Correlations with p-values
cor.test(sdt_results$d_prime, theta)
cor.test(sdt_results$criterion, theta)


#updated graph for above plot
png("sdt_rasch_plots.png", width = 1600, height = 800, res = 200)
par(mfrow = c(1, 2),
    cex.lab = 1.0, cex.axis = 0.9, cex.main = 1.0,
    mar = c(5, 5, 4, 2))

# d' vs theta
plot(theta, sdt_results$d_prime,
     xlab = expression("Rasch " * theta),
     ylab = expression(italic("d'")),
     main = expression("Lexical Discrimination vs. Rasch Ability (" * theta * ")"),
     pch = 16,
     col = rgb(0.2, 0.2, 0.2, 0.5),
     bty = "l")
abline(lm(sdt_results$d_prime ~ theta),
       col = "black", lwd = 2, lty = 1)
abline(h = 0, col = "gray60", lwd = 1, lty = 2)

# criterion vs theta
plot(theta, sdt_results$criterion,
     xlab = expression("Rasch " * theta),
     ylab = "Criterion (c)",
     main = expression("Response Bias (c) vs. Rasch Ability (" * theta * ")"),
     pch = 16,
     col = rgb(0.2, 0.2, 0.2, 0.5),
     bty = "l")
abline(lm(sdt_results$criterion ~ theta),
       col = "black", lwd = 2, lty = 1)
abline(h = 0, col = "gray60", lwd = 1, lty = 2)

dev.off()

# expect
# θ and d′: moderate to strong positive
# θ and criterion: weak or near zero


# “Signal detection analyses indicated substantial individual differences in lexical
# discrimination ability. Mean sensitivity was d′ = X (SD = Y), suggesting [poor/moderate/good] discrimination.
# Response bias varied across participants, with an average criterion of c = Z,
# indicating a [liberal/conservative/neutral] tendency to endorse items as words.
# Sensitivity was positively correlated with Rasch ability estimates (r = …), whereas response bias showed little association with ability.”


# Group-level SDT: pool responses across all participants and compute one single d′
# and one single criterion that describe the average performance of the group as a whole.
total_hits <- sum(dat[, item_is_word] == 1) # correct on word items
total_fa   <- sum(dat[, !item_is_word] == 0) #incorrect on non-word items

n_word_total    <- nrow(dat) * sum(item_is_word)
n_nonword_total <- nrow(dat) * sum(!item_is_word)

hit_rate <- (total_hits + 0.5) / (n_word_total + 1)
fa_rate  <- (total_fa   + 0.5) / (n_nonword_total + 1)

d_prime_group <- qnorm(hit_rate) - qnorm(fa_rate)
criterion_group <- -0.5 * (qnorm(hit_rate) + qnorm(fa_rate))

d_prime_group
criterion_group


# “Signal detection measures (d′ and criterion) were derived from item-level accuracy,
# treating correct responses to word items as hits and incorrect responses to
# non-word items as false alarms, with log–linear correction.


# Item-level SDT
# Treat each item as the “stimulus” being evaluated across people
# Measures: how easy the item is to detect correctly and whether people tend to misclassify it
# Tells you which words or non-words are inherently easier or harder
# | Item type | Response = correct                      | Response = incorrect            |
#   | --------- | --------------------------------------- | ------------------------------- |
#   | Word      | Hit for this item = # of people correct | Miss = # of people wrong        |
#   | Non-word  | Correct rejection = # of people correct | False alarm = # of people wrong |


  # d′ high : item is easy to detect (most people answer correctly)
  # d′ low / negative : item is confusing (many people misclassify it)
  # criterion : reflects whether the item tends to produce a liberal or conservative response
  # For word items: lower criterion → easy to identify as word
  # For non-word items: higher criterion → people are conservative
  # Essentially, you get an item difficulty-like measure from SDT,
  # similar in spirit to Rasch b parameters, but derived from raw accuracy across people.

  compute_item_sdt <- function(dat, item_is_word) {
    n_person <- nrow(dat)
    n_items  <- ncol(dat)
    n_nonword_items <- sum(!item_is_word)

    # Reconstruct per-item: proportion of responders who *said "word"* for that item.
    # For a word item: saying "word" == correct (dat == 1)
    # For a non-word item: saying "word" == incorrect (dat == 0)
    p_say_word <- numeric(n_items)
    for (j in seq_len(n_items)) {
      if (item_is_word[j]) {
        p_say_word[j] <- mean(dat[, j] == 1)    # proportion saying "word" on word item
      } else {
        p_say_word[j] <- mean(dat[, j] == 0)    # proportion saying "word" on nonword item (incorrect)
      }
    }

    # Baseline false-alarm rate: overall proportion saying "word" on all non-word items
    # (i.e., total incorrects on non-words / total non-word trials)
    total_incorrect_on_nonwords <- sum(dat[, !item_is_word] == 0)
    total_nonword_trials <- n_person * n_nonword_items
    fa_rate_overall <- (total_incorrect_on_nonwords + 0.5) / (total_nonword_trials + 1)  # log-linear correction

    # clamp to (eps, 1-eps)
    eps <- 1e-6
    fa_rate_overall <- min(max(fa_rate_overall, eps), 1 - eps)

    # Compute per-item SDT (treat hit_rate_j = p_say_word[j])
    hit_rate <- (p_say_word * n_person + 0.5) / (n_person + 1)   # log-linear per-item correction
    hit_rate <- pmin(pmax(hit_rate, eps), 1 - eps)

    z_hit <- qnorm(hit_rate)
    z_fa  <- qnorm(fa_rate_overall)

    d_prime <- z_hit - z_fa
    criterion <- -0.5 * (z_hit + z_fa)

    out <- data.frame(
      item = seq_len(n_items),
      is_word = item_is_word,
      p_say_word = p_say_word,
      hit_rate = hit_rate,
      fa_rate = rep(fa_rate_overall, n_items),
      d_prime = d_prime,
      criterion = criterion,
      stringsAsFactors = FALSE
    )
    return(out)
  }


# STEP 3: Run SDT
sdt_results <- compute_item_sdt(dat, item_is_word)
head(sdt_results)
#p_say_word high for a word item:  item is easy / strongly word-like.
#p_say_word high for a non-word item : item is confusing (many people incorrectly called it a word).
#fa_rate is the baseline confusion for non-words: the expected proportion saying “word” on non-words.
#d_prime = z(hit_rate_j) - z(fa_rate_overall):
#For word items: positive d' : item elicits more “word” responses than baseline (i.e., relatively easy/clear); negative d' : less than baseline.
#For non-word items: positive d' means this non-word elicits more “word” responses (i.e., particularly confusable) than the average non-word; negative d' means it elicits fewer “word” responses than average non-word.
#criterion here is an item-level summary combining item hit rate and baseline FA; its sign indicates whether the item tends to push responses toward “word” (negative) or away (positive), relative to baseline.

# Add item number to key
key$item_number <- 1:nrow(key)

# Merge with correct column names
flagged_with_labels <- merge(flagged_items,
                             key[, c("item_number", "IRT_Column", "Stimuli", "Word")],
                             by.x = "item",
                             by.y = "item_number")

# Print sorted by d_prime
print(flagged_with_labels[order(flagged_with_labels$d_prime),
                          c("item", "IRT_Column", "Stimuli", "is_word", "d_prime", "criterion")])



#Examination of misfitting persons
# Get misfitting person IDs
misfit_ids <- as.numeric(rownames(p_misfits))

# Look at their raw scores
cat("Raw scores of misfitting persons:\n")
rowSums(dat[misfit_ids, ])

# Compare to sample average
cat("Sample mean raw score:", mean(rowSums(dat)), "\n")
cat("Sample SD raw score:", sd(rowSums(dat)), "\n")

# Look at their Zh values
cat("\nZh values of misfitting persons:\n")
p_misfits$Zh

# Look at their theta estimates
cat("\nTheta estimates of misfitting persons:\n")
theta[misfit_ids]

# Look at their SDT parameters
cat("\nSDT parameters of misfitting persons:\n")
sdt_results[misfit_ids, c("hits", "misses", "false_alarms",
                          "correct_rejections", "d_prime", "criterion")]
