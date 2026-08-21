# TEST 1
knight_is_awake <- TRUE
can_fast_attack <- function(knight_is_awake) { 
  #FAST ATTACK ONLY IF KNIGHT IS ASLEEP
  knight_is_awake == FALSE
}


# TEST 2
knight_is_awake <- FALSE
archer_is_awake <- FALSE
prisoner_is_awake <- FALSE

can_spy <- function(knight_is_awake, archer_is_awake, prisoner_is_awake) {
    #CAN ONLY SPY IF AT LEAST SOMEONE IS AWAKE
    knight_is_awake | archer_is_awake | prisoner_is_awake
}

# TEST 3
archer_is_awake <- FALSE
prisoner_is_awake <- TRUE

can_signal_prisoner <- function(archer_is_awake, prisoner_is_awake) {

  #CAN ONLY SIGNAL IS PRISONER IS AWAKE AND ARCHER_IS_AWAKE
  prisoner_is_awake && !archer_is_awake
}

# TEST 4

knight_is_awake <- TRUE
archer_is_awake <- TRUE
prisoner_is_awake <- TRUE
pet_dog_is_present <- TRUE

can_free_prisoner <- function(knight_is_awake,
                              archer_is_awake,
                              prisoner_is_awake,
                              pet_dog_is_present) {
  (pet_dog_is_present && !archer_is_awake) || (!pet_dog_is_present && !knight_is_awake && !archer_is_awake && prisoner_is_awake)
  
}
