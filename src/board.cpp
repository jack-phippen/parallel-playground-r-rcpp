#include "board.h"

/********************************
 * Member Functions of Board Class:
 * 1. Constructor and Deconstructor
 * 2. Show board stats
 */

//constructor
Board::Board(const std::string& filename){
  spaces = readBoardCSV(filename);
}

std::vector<Space> Board::readBoardCSV(const std::string& filename){
  std::vector<Space> spaces;
  std::ifstream file(filename);
  
  //check to see if file is open
  if(!file.is_open()){
    std::cerr<<"Error opening file: "<<filename<<std::endl;
    return spaces;
  }
  
  std::string line;
  std::getline(file,line); //skip header
  
  while(std::getline(file,line)){
    std::stringstream ss(line);
    std::string id_str, name, type;
    
    std::getline(ss,id_str,',');
    std::getline(ss,name,',');
    std::getline(ss,type,',');
    
    Space space;
    space.id = std::stoi(id_str);
    space.name = name;
    space.type = type;
    
    spaces.push_back(space);
  }
  return spaces;
}

void Board::update_board(int position){
  if(position>=0&&static_cast<std::size_t>(position)<size()){
    spaces[position].landed++;
  }
}

int Board::find_space(const std::string& name) const{
  for (size_t i = 0; i<spaces.size(); i++){
    if(spaces[i].name == name) return i;
  }
  return -1; //position not found
}

int Board::find_space_by_type(const std::string& type, 
                              int current_pos) const{
  std::size_t board_size = size();
  
  for (std::size_t i = 1; i<board_size; i++){
    int pos = (current_pos+i)%board_size;
    if(spaces[pos].type == type) return pos;
    }
  return current_pos; //fall back
}

void Board::show_land_stats() const{
  for (const auto& s :spaces) {
    std::cout << s.id << "|"
              << s.name<< "|"
              << s.landed << std::endl;
  }
}

std::vector<int> Board::get_land_counts()const{
  std::vector<int> counts; 
  counts.reserve(size());
  for (const auto&s : spaces){
    counts.push_back(s.landed);
  }
  return counts; 
}