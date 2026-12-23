central_<-function(f,x,h){
  (f(x+h)-f(x))/h
}
f<-function(x){
  x^2
}

central_diference(f,2,0.1)