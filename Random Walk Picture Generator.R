# ===============================================================================
# ===============================================================================
# This is a file that allows you to save a random walk png on your computer.=====
# It also prints some statistical information about your random walk:
# ----- 1. Distribution of the frequency of the walk returning home -------------
# ----- 2. Distribution of the Ending Position for Horizontal and Vertical Values
# ----- 3. Scatterplot of Ending Poisitons --------------------------------------
# To see these plots, make the variable 'histograms;' true ----------------------
# -------------------------------------------------------------------------------
# -------------------------------------------------------------------------------
# -------------------------------------------------------------------------------
# The only things you need to change are the number of pictures saved
# and whether or not you want a picture saved. (Look for "<-------")
# -------------------------------------------------------------------------------
# ===============================================================================
# ===============================================================================

# -- Preliminary Values --
maxIterations <- 100000 # Maximum Random Walk Steps
sims <- 1000 # Number of Random Walk Simulations
distSims <- numeric(sims) # Vector for The Number of Times The Walk Goes back Home (0,0)
endingPosH <- numeric(sims) # Ending Position Horizontal Value
endingPosV <- numeric(sims) # Ending Position Vertical Value
dice <- c(1:6) # Dice - Represents the threshold between Up/Down and Left/Right 
stepSize <- 1 # Step Size for Random Walk
pics <- 2 # <---------------------------------------- How many pictures do you want Saved?
save <- TRUE # <------------------------------------- Save or No
histograms <- FALSE

# -- Making, Plotting and Saving Random Walks --
for(j in 1:pics){
  
  for(i in 1:sims){
    # Vectorized Dice Rolls
    horizontal <- cumsum(ifelse(sample(dice, size = maxIterations, replace = TRUE) > max(dice)/2,stepSize, -1*stepSize))
    vertical <- cumsum(ifelse(sample(dice, size = maxIterations, replace = TRUE) > max(dice)/2,stepSize, -1*stepSize))
    
    # Condition for Going Back Home (0,0)
    equal <- (horizontal == 0) & (vertical == 0)
    distSims[i] <- sum(equal)
    endingPosH[i] <- horizontal[maxIterations] 
    endingPosV[i] <- vertical[maxIterations]
  }
  
  # ----- Save Plot -----
  if(save){
    name <- paste("Random Walk Test", j, ".png")
    png(filename = name)
    plot(horizontal, vertical
         , axes = FALSE, xlab = "", ylab = "" # Axes (Comment out this line for no Labels or Axes)
    )
    dev.off()
  }
  
  
}

# -- Plots --
if(histograms){
  hist(distSims, col = "lightblue", main = "Distribution of Frequency of Going Back Home (0,0)", breaks = 30)
  hist(endingPosH, col = "lavender", breaks = 30)
  hist(endingPosV, col = "cyan", breaks = 30)
  plot(endingPosH, endingPosV)
}