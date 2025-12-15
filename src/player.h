#ifndef PLAYER_HPP
#define PLAYER_HPP

#include <string>
#include <RcppArmadillo.h>

class Board;

class Player{
public:
  std::string name;
  int position = 0; 
  int doubles_count = 0; 
  
  Player(const std::string& player_name);
  
  void move(int steps, Board& board);
  
  bool dice_roll(const arma::vec& dice, Board& board);
  
  void go_to_jail(Board& board);
  
  void go_to(int position);
  
  void apply_card_effect(const std::string& card_name, Board& board);
  
  void end_of_turn(Board& board);
};

#endif 