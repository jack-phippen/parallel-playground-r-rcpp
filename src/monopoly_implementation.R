###Monopoly implementation
library(R6)
#all R objects are created in the methods library. However, R6 classes
#have the most functionality, so, we're going to pursue those. (and are most
#similar to c++ in functionality)

###idea1
#build a parent class called "game". the game class will instantiate the board,
#and players via their own class. to make the class structure work, you must 
#create the inner classes first. 

#----------------
#  Board Class
#----------------
Board <-  R6Class(
  "Board",
  public=list(
  spaces = NULL,
                
  initialize = function(){
    self$spaces <- data.frame(
      id = 1:40,
      space_names = c(
        "go","mediterranian_ave","community_chest1","baltic_ave","income_tax1",
        "reading_rail","oriental_ave","chance_1","vermont_ave","connecticut_ave",
        "jail","st_charles_place","elec_company","states_ave","virginia_ave",
        "pennsylvania_rail","st_james_place","community_chest2","tennessee_ave",
        "new_york_ave","free_parking","kentucky_ave","chance_2","indiana_ave",
        "illinois_ave","b.o._rail","atlantic_ave","ventnor_ave","water_works",
        "marvin_gardens","go_to_jail","pacific_ave","no_carolina_ave",
        "community_chest3","pennsylvania_ave","short_line","chance_3",
        "park_place","luxury_tax","boardwalk"),
      type=c(
        "start","property","community_chest","property","income_tax","railroad",
        "property","chance","property","property","jail","property","utility",
        "property","property","railroad","property","community_chest","property",
        "property","free_parking","property","chance","property","property",
        "railroad","property","property","utility","property","go_to_jail",
        "property","property","community_chest","property","railroad","chance",
        "property","income_tax","property"),
      landed = 0,
      stringsAsFactors = FALSE)},
  
  update_board = function(position){
    self$spaces$landed[position] <- self$spaces$landed[position]+1
    },
  
  show_land_stats = function(){
    print(self$spaces[,c("space_names","landed")])
    },
  
  find_space = function(name=NULL,type=NULL,current_pos = NULL){
    
    if(!is.null(name)){
      #find space by name
      idx <- match(name,self$spaces$space_names)
      if(is.na(idx)) stop(paste("No space found with name:", name))
      return(idx)
      } else if (!is.null(type)){
        #find by type
        candidates <- which(self$spaces$type==type)
        
        if(length(candidates) == 0){
          stop(paste("No spaces found with type:", type))
          }
        if(is.null(current_pos)){
          #if no current position is given, just return the first match
          return(candidates[1])
          } else{
            #find the *next* occurrence of that type after current_pos
            after <- candidates[candidates>current_pos]
            if (length(after)==0){
              #wrap around the board to the first if none after current pos
              return(candidates[1])
              } else {
                return(after[1])
              }
            }
        } else {
          stop("Must provide either a name or type to find_space(")
        }
    }
    )
)

#----------------
#  Player Class
#----------------
Player <- R6Class(
  "Player",
  public= list(
    name = NULL,
    position = 1, #start at go (position 1),
    doubles_count = 0,
                  
    initialize = function(name){
      self$name <- name
      },
    
    move = function(steps, board){
      board_size <- nrow(board$spaces)
      #move around the board based on dice roll in game class
      self$position <- (self$position + steps - 1) %% board_size + 1
      },
                    
    dice_roll = function(dice,board){
      total <- sum(dice)
      is_double <- dice[1]==dice[2]
                      
      if(is_double){
        self$doubles_count <- self$doubles_count+1
        if(self$doubles_count == 3){
          self$doubles_count <- 0
          self$go_to_jail(board)
          return(FALSE) #turn ends in jail
          }
        self$move(total,board)
        return(TRUE) #tells us if player gets another turn
        } else {
          self$doubles_count <- 0
          self$move(total,board)
          return(FALSE) #turn ends normally. 
        }
      },
    
    go_to_jail = function(board){
      jail_position <- board$find_space("jail")
      self$go_to(jail_position,board)
      },
    
    go_to = function(position, board){
      self$position <- position
      },
    
    apply_card_effect = function(card_name, board){
      # Check if a corresponding function exists
      if (exists(card_name, mode = "function")) {
        card_fn <- get(card_name, mode = "function")
        card_fn(self, board)  # apply the card effect
        } else {
          # report if card doesnt exist (maybe take this out?)
          #message(paste("Card effect not implemented:", card_name))
        }
      },
    
    end_of_turn = function(board){
      board$update_board(self$position)
      #message("Player",self$name, "ended turn on position ", self$position)
    }
    )
  )

#----------------
#  Game Class
#----------------
Game <- R6Class(
  "Game",
  public = list(
    board = NULL,
    players = NULL,
    turn = 1,
    round = 1,
    chance_cards = NULL,
    chance_deck = NULL,
    chest_cards = NULL,
    chest_deck = NULL,
    
    initialize = function(player_names){
      self$board <- Board$new()
      self$players <- lapply(player_names,Player$new)
      
      #define cards
      self$chance_cards <- list(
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
      )
      
      self$chest_cards <- list(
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
      )
      
      self$chance_deck <- sample(self$chance_cards)
      self$chest_deck <- sample(self$chest_cards)
    },
    
    draw_card = function(deck_name){
      deck <- self[[deck_name]] #access deck dynamically, 
      
      #reshuffle if deck is empty
      if(length(deck)==0){
        
        if(deck_name=="chance_deck"){
          deck <- sample(self$chance_cards)
        } else if(deck_name=="chest_deck"){
          deck <- sample(self$chest_cards)
        }
      }
      #draw top card
      card <- deck[[1]]
      deck <- deck[-1]
      
      #save updated deck
      self[[deck_name]] <- deck
      
      return(card)
    },
    
    roll_dice = function() sample(1:6,2,replace=TRUE),
    
    next_turn = function(){
      player <- self$players[[self$turn]]
      dice <- self$roll_dice()
      
      rolled_double <- player$dice_roll(dice, self$board)
      
      #check for card space
      space_type <- self$board$spaces$type[player$position]
      if(space_type == "chance"){
        card <- self$draw_card("chance_deck")
        player$apply_card_effect(card,self$board)
      } else if (space_type=="community_chest"){
        card <- self$draw_card("chest_deck")
        player$apply_card_effect(card,self$board)
      }
      
      #recheck for space (did we move?)
      space_type <- self$board$spaces$type[player$position]
      #check for go to jail space (thankfully, the space type works!)
      if(space_type == "go_to_jail"){
        player$go_to_jail(self$board)
        rolled_double <- FALSE #player turn ends if you land on go to jail
      }
      
      
      #move to the next player's turn--if we didn't roll doubles.
      if(!rolled_double){
        player$end_of_turn(self$board)
      if(self$turn == length(self$players)){
        self$turn <- 1
        self$round <- self$round +1
        } else {
        self$turn <- self$turn+1
        }
      }
      },
    
    run_and_collect = function(max_round=100){
      #start timer
      start_time <- Sys.time()
      
      while(self$round <= max_round){
        self$next_turn()
      }
      end_time <- Sys.time()
      elapsed_time <- as.numeric(difftime(end_time,start_time,units = "secs"))
      
      #get land stats
      land_counts <- self$board$spaces$landed
      names(land_counts) <- self$board$spaces$space_names
      
      list(
        land_counts = land_counts,
        runtime = elapsed_time
      )
    }
  )
)

#----------
# Global Card functions
#---------

#chance deck cards
# "advance_to_boardwalk",
advance_to_boardwalk <- function(player, board){
  player$go_to(board$find_space(name="boardwalk"),board)
}
# "advance_to_go",
advance_to_go <- function(player,board){
  player$go_to(board$find_space(name="go"),board)
}
# "advance_to_illinois_ave",
advance_to_illinois_ave <- function(player,board){
  player$go_to(board$find_space(name="illinois_ave"),board)
}
# "advance_to_st_charles_place",
advance_to_st_charles_place <- function(player,board){
  player$go_to(board$find_space(name="st_charles_place"),board)
}
# "advance_to_the_nearest_railroad",
advance_to_the_nearest_railroad <- function(player,board){
  player$go_to(board$find_space(type="railroad",
                                current_pos = player$position),
               board)
}
# "advance_to_the_nearest_utility",
advance_to_the_nearest_utility <- function(player,board){
  player$go_to(
    board$find_space(type="utility",
                     current_pos = player$position),
    board
  )
}
# "go_back_three_spaces",
go_back_three_spaces <- function(player,board){
  player$move(-3,board)
}
# "go_to_jail",
go_to_jail <- function(player,board){
  player$go_to(
    board$find_space(name="jail"),
    board
  )
}
# "take_a_trip_to_reading_railroad",
take_a_trip_to_reading_railroad <- function(player,board){
  player$go_to(
    board$find_space(name="reading_rail"),
    board
  )
}




#---------
#Return game stats
#----------
