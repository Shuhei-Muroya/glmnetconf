# make_input_lars<-function(X){
#   X<-as.matrix(X)
#   n<-nrow(X)
#   p<-ncol(X)
#   V<-cov(X)
#   eigen<-eigen(V)$values
#   a<- tail(eigen, 5)
#   tail_input <- a[5:1]
#   vec<-c(n,p,head(eigen,5),tail_input)
#   return(vec)
# }

make_input_lars <- function(X){
  X <- as.matrix(X)
  n <- nrow(X); p <- ncol(X)
  col_sd <- apply(X, 2, sd)
  col_sd[col_sd == 0] <- 1
  X <- sweep(X, 2, col_sd, FUN = "/")
  V <- (t(X) %*% X) / n
  ev <- eigen(V, only.values = TRUE)$values
  ev <- eigen(V)$values
  vec <- c(n, p, head(ev, 10), rev(tail(ev, 10)))
  return(vec)
}
make_input <- function(X, k = 10){
  # glmnet-MLP の入力：相関行列（中心化 + 標準化した標本共分散行列）の固有値
  # 学習データ（recompute_ev の compute_ev_features）と同じ計算
  X  <- as.matrix(X)
  n  <- nrow(X); p <- ncol(X)
  ev <- eigen(cor(X), symmetric = TRUE, only.values = TRUE)$values
  vec <- c(n, p, head(ev, k), rev(tail(ev, k)))
  return(vec)
}
# make_input <- function(X){
#   X <- as.matrix(X)
#   n <- nrow(X); p <- ncol(X)
#   col_sd <- apply(X, 2, sd)
#   col_sd[col_sd == 0] <- 1
#   X <- sweep(X, 2, col_sd, FUN = "/")
#   V <- (t(X) %*% X) / n
#   ev <- eigen(V, only.values = TRUE)$values
#   ev <- eigen(V)$values
#   vec <- c(n, p, head(ev, 10), rev(tail(ev, 10)))
#   return(vec)
# }

# make_input <- function(X){
#   X <- as.matrix(X)
#   n <- nrow(X)
#   p <- ncol(X)
#   V <- cov(X)
#   eigen <- eigen(V)$values
#   tail_input <- rev(tail(eigen, 10))
#   vec <- c(n, p, head(eigen, 10), tail_input)
#   return(vec)
# }
