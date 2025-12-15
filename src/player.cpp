#include "player.h"
#include "board.h"

#include <unordered_map>
#include <functional>

using namespace Rcpp;

//create player class (constructor)
Player::Player(const std::string& player_name){
  name = player_name;
}

void Player::move(int steps, Board& board){
  int board_size = board.size();
  //update player position
  position = (position+steps+board_size)%board_size;
}

bool Player::dice_roll(const arma::vec& dice, Board& board){
  int total = dice[0]+dice[1];
  bool is_double = dice[0] == dice[1];
  
  if (is_double){
    doubles_count++;
    if(doubles_count == 3){
      doubles_count = 0;
      go_to_jail(board);
      return false;
    }
    move(total,board);
    return true;
  } else {
    doubles_count = 0;
    move(total, board);
    return false;
  }
}

void Player::go_to_jail(Board& board){
  int jail_position = board.find_space("jail");
  go_to(jail_position);
}

void Player::go_to(int pos){
  //update player position
  position = pos;
}

void Player::apply_card_effect(const std::string& card_name, Board& board){
  static const std::unordered_map<std::string, 
                                  std::function<void(Player&, Board&)>> card_map = {
                                    {"advance_to_boardwalk",
                                     [](Player& p,Board& b){p.go_to(b.find_space("boardwalk"));}},
                                    {"advance_to_go",
                                     [](Player& p,Board& b){p.go_to(b.find_space("go"));}},
                                    {"advance_to_illinois_ave",
                                     [](Player& p, Board& b){p.go_to(b.find_space("illinois_ave"));}},
                                    {"advance_to_st_charles_place",
                                     [](Player& p, Board& b){p.go_to(b.find_space("st_charles_place"));}},
                                    {"advance_to_the_nearest_railroad",
                                     [](Player& p,Board& b){p.go_to(b.find_space_by_type("railroad",p.position));}},
                                    {"advance_to_the_nearest_utility",
                                     [](Player& p, Board& b){p.go_to(b.find_space_by_type("utility", p.position));}},
                                    {"go_back_three_spaces",
                                     [](Player& p,Board& b){p.move(-3,b);}},
                                    {"go_to_jail",
                                     [](Player& p, Board& b){p.go_to_jail(b);}},
                                    {"take_a_trip_to_reading_railroad",
                                     [](Player& p,Board& b){p.go_to(b.find_space("reading_rail"));}},
                                  }; 
  
  auto it = card_map.find(card_name);
  if(it!=card_map.end()){
    it -> second(*this,board);
  }
}

void Player::end_of_turn(Board& board){
  board.update_board(position);
}
  
