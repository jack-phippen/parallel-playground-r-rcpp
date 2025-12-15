#include <RcppArmadillo.h>

//[[Rcpp::depends(RcppArmadillo)]]
using namespace Rcpp;

//this code recreates the MCMC sampler code found in Example 7.2 from 
//Computational Statistics, Givens Hotelling 2nd Edition

//log-likelihood function for numerical stability
//[[Rcpp::export]]
double log_f(double delta, arma::vec y){
  //add robustness for small/large delta
  if(delta<=0.0||delta>=1){
    return -std::numeric_limits<double>::infinity(); //invalid weights
  }
  
  double log_sum = 0.0;
  
  for(unsigned int i = 0; i<y.n_elem ; ++i){
    double yi = y[i];
    
    //eval log densities
    double logf1 = R::dnorm(yi, 7, 0.5,1);
    double logf2 = R::dnorm(yi,10,0.5,1);
    
    //eval weights of mixture
    double a = std::log(delta) + logf1;
    double b = std::log((1.0-delta)) + logf2;
    
    //log-sum-exp to avoid underflow
    double m = std::max(a,b);
    log_sum += m + std::log(std::exp(a-m)+std::exp(b-m));
  }
  
  return log_sum;
}

//[[Rcpp::export]]
List mcmc_rcpp(int niters, double init_delta, arma::vec y){
  //initialize and create vectors to store values. 
  arma::vec delta_samples(niters+1); 
  arma::vec accept(niters+1, arma::fill::zeros);//fill the accept vector with zeros
  
  delta_samples[0] = init_delta; //author's randomly sampled from prior.
  
  //perform MH algorithm
  for(int i=1; i<niters+1; i++){
    double d_t = delta_samples[i-1];
    double prop_d = R::rbeta(1.0,1.0); //to match authors. Could really just do runif
    
    //evaluate MH ratio
    double log_r = log_f(prop_d, y)-log_f(d_t, y);
    
    //default, keep current state
    delta_samples[i] = d_t;
    
    //accept? 
    if(std::log(R::runif(0.0,1.0))<log_r){
      accept[i] = 1.0;
      delta_samples[i] = prop_d;
    }
  }
  
  List samples = List::create(_["delta"]=delta_samples,
                              _["accept"]=accept);
  
  return samples;    
}