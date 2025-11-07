require(tidyverse)
require(lme4)

# load flexplot
pkg_path = normalizePath("~/Documents/R Packages/flexplot", mustWork = TRUE)
devtools::load_all(pkg_path)

# read in dataset
d = read.csv("data/normal.csv") 
  # x1 has a large random effect, while x2 has a small one

# fit initial random intercept model
intercept_model = lmer(y~1 + (1 | ID), data=d)
true_model      = lmer(y~x1*a + x2 + I(x2^2) + (x1 + x2| ID), data=d)
d$res = residuals(intercept_model)
flexplot(res~x1, data=d)
d$res = residuals(true_model)
flexplot(res~x1, data=d)
  
cluster_adjusted_scatter(y~x1,     data=d, random = ~(x1|ID))
cluster_adjusted_scatter(y~x1 + a, data=d, random = ~(x1|ID))
cluster_adjusted_scatter(y~x1,     object = true_model)
cluster_adjusted_scatter(y~x1 + a, object = true_model)



mod = lmer(y~x1 + (x1 | ID), data=d)
visualize(mod, plot="model", formula = y~x1 + ID, sample = 200)
# add a random slope for x1
mod = lmer(y~x1 + x2 + (1|ID), data=d)
d$res = residuals(mod)
flexplot(res~x1, data=d)
flexplot(res~x2, data=d)
  # still a slight random effect for x2

mod = lmer(y~x1 + x2 + (x1 + x2|ID), data=d)
d$res = residuals(mod)
flexplot(res~x1, data=d)
flexplot(res~x2, data=d)


full = lmer(y~x1 + x2 + (x1 + x2|ID), data=d)
red  = lmer(y~x1 + x2 + (x1     |ID), data=d)

model.comparison(full, red)








cas_adjustment


%>%
  mutate(cls_did_eval = log(cls_did_eval))


mod = lmer(score~1 + (1 | prof_ID), data=evals)
cluster_adjusted_scatter(score~age, object = mod)
evals$res = compute_cas_from_model(mod, "score")$score_adj
flexplot(res~bty_avg, data=evals)


# two ways to use this:
# 1. fit a model first (most flexibility)
mod = lmer(score~age + (1 | prof_ID), data=evals)
cluster_adjusted_scatter(score~age, object = mod)
# 2. without a model (easier)
cluster_adjusted_scatter(score~age, data=evals, random = ~(1 | prof_ID))

# let's look at beauty!
cluster_adjusted_scatter(score~bty_avg + gender, 
                         data=evals, 
                         random = ~(1|prof_ID), smooth=F) +
                            geom_smooth(se=F, span = .99)
# what??? beauty doesn't make a difference????
# maybe it interacts with gender...
evals %>% distinct(prof_ID, gender) %>% 
  count(gender, name = "n_professors")

mod = lmer(score~bty_avg*gender + (1 | prof_ID), data=evals)
cluster_adjusted_scatter(score~bty_avg + gender, object = mod, smooth=F) +
  geom_smooth(se=F, span = .95)
# what???? it matters more for males than females???
# still...beauty doesn't make as much of a difference as I would've thought...
# do ratings change as a function of age?
mod = lmer(score~bty_avg*gender + age + (1 | prof_ID), data=evals)
cluster_adjusted_scatter(score~bty_avg | gender + age, object = mod, smooth=F, ghost.line="black") 
# nope, not really

# can we get rid of age?
mod = lmer(score~bty_avg*gender + age + I(age^2) + (1 | prof_ID), data=evals)
cluster_adjusted_scatter(score~age | gender + bty_avg, object = mod, smooth=T, ghost.line="black") 
full    = lmer(score~bty_avg*gender + age + (1 | prof_ID), data=evals)
reduced = lmer(score~bty_avg*gender       + (1 | prof_ID), data=evals)
model.comparison(full, reduced)
# why yes...yes we can. 

# how about the interaction?
full    = lmer(score~bty_avg*gender + (1 | prof_ID), data=evals)
reduced = lmer(score~bty_avg+gender + (1 | prof_ID), data=evals)
model.comparison(full, reduced)
# I guess there's not an interaction. Oh well!






cluster_adjusted_scatter(score~bty_avg + gender | age, object = reduced, smooth=F) 

mod = lmer(score~cls_did_eval + (cls_did_eval | prof_ID), data=evals)
visualize(mod, plot="model", sample=100, score~cls_did_eval + prof_ID)
cluster_adjusted_scatter(score~cls_did_eval, object = mod, smooth=F) +
  geom_smooth(se=F, span = .95)



cluster_adjusted_scatter(score~bty_avg | rank, data=evals, random = ~(1|prof_ID))
cluster_adjusted_scatter(score~cls_did_eval | rank, data=evals, random = ~(1|prof_ID))
cluster_adjusted_scatter(score~gender , data=evals, random = ~(1|prof_ID))
cluster_adjusted_scatter(score~rank , data=evals, random = ~(1|prof_ID))
cluster_adjusted_scatter(score~pic_outfit , data=evals, random = ~(1|prof_ID))
cluster_adjusted_scatter(score~pic_color , data=evals, random = ~(1|prof_ID))
head(evals)

d = read.csv("data/nonlinear.csv")
cluster_adjusted_scatter(y~x1 + a | b, data=d, random = ~(1|ID), smooth=F) +
  geom_smooth(se=F, span = .95)
cluster_adjusted_scatter(y~x2 + a, data=d, random = ~(1|ID))








m = lmer(score ~ age + gender + (1|prof_ID), data = evals)
cluster_adjusted_scatter(score~age | gender, object = m, ghost.line="green") +
  geom_smooth()


m = lmer(score ~ bty_avg + gender + (1|prof_ID), data = evals)
cluster_adjusted_scatter(score~bty_avg | gender, object = m, ghost.line="green") +
  geom_smooth()




set.seed(232112)
d = read.csv("data/simpsons.csv") %>%
  mutate(x = scale(x),
         y  = scale(y))

#youtube_plot(p, "simpsons", path="plots/")

set.seed(232112)
points_sum = d %>%
  dplyr::filter(cluster %in% c("c11", "c18", "c2", "c23", "c6")) %>%
  group_by(cluster) %>%
  summarize(across(c(x,y), mean))
k = d %>%
  dplyr::filter(cluster %in% c("c11", "c18", "c2", "c23", "c6")) 
p = ggplot(data=k, aes(x,y, colour=cluster, shape = cluster, line=cluster)) +
  geom_point(alpha=.3) +
  geom_line(stat="smooth", method="lm", se=F, alpha = .7) +
  theme_bw()
youtube_plot(p, "simpsons1", path="plots/")
mod_par = coef(lm(y~x, data=points_sum))
q = p + geom_point(data=points_sum, color="black", size=4) +
  geom_abline(slope = mod_par[2], intercept = mod_par[1])
youtube_plot(q, "simpsons2", path="plots/")


time = runif(400, 0, 50)
y = .6*time + 10*sin(time) + rnorm(length(time), 0, 4)
plot(time,y)

require(lme4)

mod = lmer(Reaction ~ Days + (Days | Subject), sleepstudy)
cluster_adjusted_scatter(Reaction~Days, object = mod)





?evals
