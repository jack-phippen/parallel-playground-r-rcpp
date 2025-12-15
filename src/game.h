#ifndef GAME_HPP
#define GAME_HPP

#include <RcppArmadillo.h>
#include <vector>
#include <string>
#include <random>
#include <chrono>

#include "board.h"
#include "player.h"

class Board;
class Player;

//define container to return run stats
struct GameStats{
  std::vector<int> land_counts;
  double runtime;
};

class Game{
public:
  Board board;
  std::vector<Player> players;
  
  std::mt19937 rng;
  unsigned int seed;
  
  std::size_t turn = 0;
  int round = 1;
  
  Game(const std::vector<std::string>& player_names,
       const std::string& filename,
       unsigned int seed = 1234);
  
  std::vector<std::string> chance_cards;
  std::vector<std::string> chance_deck;
  std::vector<std::string> chest_cards;
  std::vector<std::string> chest_deck;
  
  std::string draw_card(const std::string& deck_name);
  
  arma::vec roll_dice();
  
  void next_turn();
  
  bool game_over() const;
  
  GameStats run_and_collect(int max_round = 100);
};

#endif