RII<-function(x,a) {
  y<-NULL
  for (i in 1:length(x)) {
    y<-c(y,(x[i]-a)/(x[i]+a))
  }
  y
}
