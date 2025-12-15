#include "game.h"
#include "player.h"
#include "board.h"
#include <RcppArmadillo.h>
#include <RcppThread.h>

using namespace Rcpp;

//[[Rcpp::depends(RcppArmadillo)]]
//[[Rcpp::depends(RcppThread)]]

//[[Rcpp::export]]
Rcpp::List simulate_monopoly_cpp(std::vector<std::string> player_names,
                             std::string filename,
                             unsigned int seed){
  GameStats results;
  Game game(player_names,filename, seed);
  results = game.run_and_collect();
  
  int num_space = results.land_counts.size();

  arma::vec land_counts(num_space);
  
  for (int i = 0; i<num_space; ++i){
    land_counts[i] = results.land_counts[i];
  }
  
  double runtime = results.runtime;
  
  return Rcpp::List::create(
    Rcpp::Named("land_counts") = land_counts,
    Rcpp::Named("runtime") = runtime
  );
  
}

//[[Rcpp::export]]
Rcpp::List simulate_monopoly_parallel_cpp(int n_games,
                             int n_threads,
                             std::string filename,
                             std::vector<std::string> player_names){

  std::vector<GameStats> results(n_games);
  int chunks = 500;

  RcppThread::parallelFor(0,n_games,[&](int i){
    Game game(player_names, filename,i+3);
    results[i] = game.run_and_collect(); //use default 100 round game

    if(i%chunks == 0){
      RcppThread::Rcout << "Approx. progress: game " << i << "/"
                        << n_games << " completed.\n";
      RcppThread::checkUserInterrupt();
    }
  }, n_threads);

  int n_spaces = results[0].land_counts.size();
  arma::mat land_matrix(n_games, n_spaces);
  arma::vec mean_land(n_spaces, arma::fill::zeros);
  arma::vec runtimes(n_games);

  for(int i = 0; i <n_games; ++i){
    for(int j = 0; j<n_spaces; ++j){
      land_matrix(i,j) = results[i].land_counts[j];
      mean_land[j] += results[i].land_counts[j];
    }
    runtimes[i] = results[i].runtime;
  }
  mean_land /= (n_games*player_names.size());

  return Rcpp::List::create(
    Rcpp::Named("land_counts") = land_matrix,
    Rcpp::Named("mean_land_prob") = mean_land,
    Rcpp::Named("runtimes") = runtimes
  );
}

