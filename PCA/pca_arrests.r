# Examine the arrest data
apply(USArrests, 2, mean)

apply(USArrests, 2, var)

plot(pressure)

# PCA with stanradized variables
pr.out <- prcomp(USArrests, scale = TRUE)
pr.out$center
pr.out$scale

# PC loading vectors
pr.out$rotation

biplot(pr.out, scale = 0)

pr.out$rotation <- -pr.out$rotation
pr.out$x <- -pr.out$x
biplot(pr.out, scale = 0)

pr.out$sdev

# Explained variance
pr.var <- pr.out$sdev^2
pr.var

pve <- pr.var / sum(pr.var)
pve
par(mfrow = c(1, 2))
plot(pve,
  xlab = "Principal Component",
  ylab = "Proportion of Variance explained", ylim = c(0, 1),
  type = "b"
)
plot(cumsum(pve),
  xlab = "Principal Component",
  ylab = "Cumulative proportion of Variance Explained",
  ylim = c(0, 1), type = "b"
)
