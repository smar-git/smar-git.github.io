library(demography)
library(forecast)
library(lifecontingencies)
italyDemo<-hmd.mx(country="ITA", username="sara.martino@ntnu.no",
                  password="5g5jnJF-;i..d'#", label="Italy")


par(mfrow=c(1,3))
plot(italyDemo,series="male",datatype="rate", main="Male rates")
plot(italyDemo,series="female",datatype="rate", main="Female rates")
plot(italyDemo,"total",datatype="rate", main="Total rates")
italyLcaM<-lca(italyDemo,series="male",max.age=100)


data.frame(age = 0:100, alpha_x = italyLcaM$ax) %>%
  ggplot() + geom_line(aes(age, alpha_x)) +
  ggtitle("Age effect", subtitle = "Males - Italy")
ggsave("figures/alpha_x.png")

data.frame(year = 1872:2023, kappa_t = italyLcaM$kt) %>%
  ggplot() + geom_line(aes(year, kappa_t)) +
  ggtitle("Time effect", subtitle = "Males - Italy")
ggsave("figures/kappa_t.png")


data.frame(age = 0:100, beta_x = italyLcaM$bx) %>%
  ggplot() + geom_line(aes(age, beta_x)) +
  ggtitle("Age specific change", subtitle = "Males - Italy")
ggsave("figures/beta_x.png")
