#include "game.h"
#include "player.h"
#include "board.h"

#include <algorithm>
#include <random>
#include <chrono>

Game::Game(const std::vector<std::string>& player_names,
           const std::string& filename,
           unsigned int seed):
  board(filename),
  players(),
  rng(seed),
  seed(seed)
  {
  //instantiate players
  for (const auto& name : player_names){
    players.emplace_back(name);
  }
  
  //define the cards
  //chance deck
  chance_cards = {
    "advance_to_boardwalk",
    "advance_to_go",
    "advance_to_illinois_ave",
    "advance_to_st_charles_place",
    "advance_to_the_nearest_railroad",
    "advance_to_the_nearest_railroad",
    "advance_to_the_nearest_utility",
    "bank_pays_you",
    "get_out_of_jail_free",
    "go_back_three_spaces",
    "go_to_jail",
    "make_general_repairs",
    "speeding_fine",
    "take_a_trip_to_reading_railroad",
    "pay_each_player_50",
    "building_loan_matures"
  };
  
  //community chest
  chest_cards = {
    "advance_to_go",
    "bank_error",
    "doctors_fee",
    "from_sale_of_stock_you_get",
    "get_out_of_jail_free",
    "go_to_jail",
    "holiday_fund_matures",
    "income_tax_refund",
    "birthday_money",
    "life_insurance_matures",
    "pay_hospital_fees",
    "receive_25_consult",
    "street_repair",
    "won_second_in_beauty_contest",
    "inherit_100"
  };
  
  //shuffle the decks
  chance_deck = chance_cards;
  std::shuffle(chance_deck.begin(),chance_deck.end(),rng);
  
  chest_deck = chest_cards;
  std::shuffle(chest_deck.begin(),chest_deck.end(),rng);
}

std::string Game::draw_card(const std::string& deck_name){
  std::vector<std::string>& deck = 
    (deck_name=="chance") ? chance_deck : chest_deck;
  
  if(deck.empty()){
    deck=(deck_name=="chance") ? chance_cards : chest_cards;
    std::shuffle(deck.begin(),deck.end(),rng);
  }
  
  std::string card = deck.back();
  deck.pop_back();
  return card;
}

arma::vec Game::roll_dice(){
  std::uniform_int_distribution<int> dist(1,6);
  
  arma::vec dice(2);
  dice[0] = dist(rng);
  dice[1] = dist(rng);
  
  return dice;
}

void Game::next_turn(){
  Player& player = players[turn];
  arma::vec dice = roll_dice();
  
  //check for a double and move dice total
  bool rolled_double = player.dice_roll(dice,board);
  
  //check for a card space
  std::string space_type = board.get_space(player.position).type;
  if(space_type == "chance"){
    std::string card = draw_card("chance");
    player.apply_card_effect(card,board);
  } else if(space_type=="community_chest"){
    std::string card = draw_card("chest");
    player.apply_card_effect(card,board);
  }
  
  //did we move at all? 
  space_type = board.get_space(player.position).type;
  
  //are we going to jail? 
  if(space_type=="go_to_jail"){
    player.go_to_jail(board);
    rolled_double = false;
  }
  
  
  //if we didn't roll doubles, move to the next player, otherwise go again. 
  if(!rolled_double){
    player.end_of_turn(board);
    turn++;
    if(turn >= players.size()){
      turn = 0;
      round++;
    }
  }
}

bool Game::game_over() const {
  return round>100;
}

GameStats Game::run_and_collect(int max_round){
  using clock = std::chrono::high_resolution_clock;
  auto start = clock::now();
  
  while (round<=max_round){
    next_turn();
    if(game_over()) break;
  }
  
  auto end = clock::now();
  std::chrono::duration<double> elapsed_time = end - start;
  
  GameStats stats;
  stats.land_counts = board.get_land_counts();
  stats.runtime = elapsed_time.count();
  return stats;
}
