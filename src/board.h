#ifndef BOARD_HPP
#define BOARD_HPP

#include <vector>
#include <string>
#include <iostream>
#include <fstream>
#include <sstream>

struct Space{
  int id;
  std::string name;
  std::string type;
  int landed = 0;
};

//class responsible for storing and managing space statistics
class Board{
private:
  std::vector<Space> spaces;

public:
  Board(const std::string& filename);
  
  std::size_t size() const{return spaces.size();}
  
  void update_board(int position);
  
  int find_space(const std::string& name) const;
  
  int find_space_by_type(const std::string&type,
                         int current_pos) const;
  void show_land_stats() const;
  
  const Space& get_space(int index) const{return spaces.at(index);}
  
  std::vector<int> get_land_counts() const; 
  
private:
  std::vector<Space> readBoardCSV(const std::string& filename);
};

#endif