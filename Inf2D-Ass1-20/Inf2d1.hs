-- Inf2d Assignment 1 2017-2018
-- Matriculation number:
-- {-# OPTIONS -Wall #-}


module Inf2d1 where

import Data.List (sortBy, elemIndices, elemIndex)
import ConnectFourWithTwist




{- NOTES:

-- DO NOT CHANGE THE NAMES OR TYPE DEFINITIONS OF THE FUNCTIONS!
You can write new auxillary functions, but don't change the names or type definitions
of the functions which you are asked to implement.

-- Comment your code.

-- You should submit this file when you have finished the assignment.

-- The deadline is the  10th March 2020 at 3pm.

-- See the assignment sheet and document files for more information on the predefined game functions.

-- See the README for description of a user interface to test your code.

-- See www.haskell.org for haskell revision.

-- Useful haskell topics, which you should revise:
-- Recursion
-- The Maybe monad
-- Higher-order functions
-- List processing functions: map, fold, filter, sortBy ...

-- See Russell and Norvig Chapters 3 for search algorithms,
-- and Chapter 5 for game search algorithms.

-}

-- Section 1: Uniform Search

-- 6 x 6 grid search states

-- The Node type defines the position of the robot on the grid.
-- The Branch type synonym defines the branch of search through the grid.
type Node = Int
type Branch = [Node]
type Graph= [Node]

numNodes::Int
numNodes = 4



-- The next function should return all the possible continuations of input search branch through the grid.
-- Remember that the robot can only move up, down, left and right, and can't move outside the grid.
-- The current location of the robot is the head of the input branch.
-- Your function should return an empty list if the input search branch is empty.
-- This implementation of next function does not backtrace branches.


-- Check for an empty input branch first and if so return an empty list
-- 
next::Branch -> Graph ->  [Branch]
next [] g = []
next branch g = [node : branch | node <- nextNodes]
  where
    lastNode = head branch
    nextNodes = [n | (n, indicator) <- zip [0..(sizeOfGraph g)-1] (drop (lastNode * (sizeOfGraph g)) g), indicator /= 0]



-- |The checkArrival function should return true if the current location of the robot is the destination, and false otherwise.

-- We simply do an equality check on the 2 inputted nodes to see if the curNode is the destination
checkArrival::Node -> Node -> Bool
checkArrival destination curNode = destination == curNode


-- To check if a node is explored we simply need to check if it is an element of the explored list
-- Since explored has the same number and order of inputs as elem we can simply use the former as a pseudonym of the latter
explored::Node-> [Node] ->Bool
explored = elem 



-- Section 3 Uniformed Search
-- | Breadth-First Search
-- The breadthFirstSearch function should use the next function to expand a node,
-- and the checkArrival function to check whether a node is a destination position.
-- The function should search nodes using a breadth first search order.


breadthFirstSearch::Graph -> Node->(Branch ->Graph -> [Branch])->[Branch]->[Node]->Maybe Branch

-- If we have no more branches to check then we return nothing as no further searching can be done
breadthFirstSearch _ _ _ [] _ = Nothing

breadthFirstSearch g destination next branches exploredList
  -- Check if the first branch ends in the destination node and if so return said branch
  | checkArrival destination (head $ head branches) = Just (head branches)

  -- If not we generate the new branches to check, update the explored list, and recursively call the search
  | otherwise = breadthFirstSearch g destination next newBranches newExploredList
    where
      -- Remove the branch that we checked in the beginning and then add the unexplored nodes that can be reached from
      -- that branch to the end of the branches list
      newBranches =  (tail branches) ++ [b | b <- (next (head branches) g), not $ explored (head b) exploredList]

      -- Add the node we checked at the start to the explored list
      newExploredList = (head $ head branches) : exploredList

-- | Depth-Limited Search
-- The depthLimitedSearch function is similiar to the depthFirstSearch function,
-- except its search is limited to a pre-determined depth, d, in the search tree.



depthLimitedSearch::Graph ->Node->(Branch ->Graph-> [Branch])->[Branch]-> Int->[Node]-> Maybe Branch

-- If we have no branches to search further then we return nothing
depthLimitedSearch _ _ _ [] _ _ = Nothing


depthLimitedSearch g destination next branches d exploredList
  -- Check if the first branch in the branches list ends in the destination, if so return said branch
  | checkArrival destination (head $ head branches) = Just (head branches)

  -- If the first branch in the branches list exceeds the depth limit then we discard it and recursivly call the search function
  -- with the rest of the branches and the explored list containing only the nodes visited by the non discarded branches
  -- This way of resetting the explored list will result in duplicates but this shouldn't affect running time much for small graphs
  | length (head branches) > d = depthLimitedSearch g destination next (tail branches) d (foldr (++) [] (tail branches))

  -- Otherwise we generate new branches to check, discard the branch we already checked, update the explored list and call the search
  -- recursively
  | otherwise = depthLimitedSearch g destination next newBranches d newExploredList
      where

        -- Generate the branches that follow from the first branch and result in an unexplored node if it doesn't exceed the depth limit
        nextBranches = if (length (head branches) <= d) then  [b | b <- next (head branches) g, not $ explored (head b) exploredList] else []
        
        -- Add the newly generated branches to the front of the branches list
        newBranches = nextBranches ++ tail branches
        
        -- Add the node we checked at the start to the explored list
        newExploredList = (head $ head branches) : exploredList



-- | Section 4: Informed search

-- | AStar Helper Functions

-- | The cost function calculates the current cost of a trace. The cost for a single transition is given in the adjacency matrix.
-- The cost of a whole trace is the sum of all relevant transition costs.
cost :: Graph ->Branch  -> Int
cost _ [] = 0
cost [] _ = 0
cost gr branch = sum [head (drop (((sizeOfGraph gr) * from) + to) gr) | (to, from) <- zip (init branch) (tail branch)]




-- | The getHr function reads the heuristic for a node from a given heuristic table.
-- The heuristic table gives the heuristic (in this case straight line distance) and has one entry per node. It is ordered by node
-- (e.g. the heuristic for node 0 can be found at index 0 ..)

-- To find the cost we simply access the corresponding element in the heuristic table array using !!
getHr:: [Int]->Node->Int
getHr hrTable node = hrTable!!node


-- | A* Search
-- The aStarSearch function uses the checkArrival function to check whether a node is a destination position,
---- and a combination of the cost and heuristic functions to determine the order in which nodes are searched.
---- Nodes with a lower heuristic value should be searched before nodes with a higher heuristic value.

aStarSearch::Graph->Node->(Branch->Graph -> [Branch])->([Int]->Node->Int)->[Int]->(Graph->Branch->Int)->[Branch]-> [Node]-> Maybe Branch

-- If there are no branches to search we return nothing
aStarSearch _ _ _ _ _ _ [] _ = Nothing

aStarSearch g destination next getHr hrTable cost branches exploredList
  
  -- Check if the current branch ends in a destination node, if so return that branch
  | checkArrival destination (head currBranch) = Just currBranch

  -- If the current branch is explored already recursivley call the search without that branch
  | explored (head currBranch) exploredList = aStarSearch g destination next getHr hrTable cost [b |b<-branches, b /= currBranch] exploredList
  | otherwise = aStarSearch g destination next getHr hrTable cost newBranches newExploredList
  where
    -- Set the current branch as the branch with the minimum cost + heuristic
    (_, currBranch) = minimum [((getHr hrTable (head branch)) + (cost g branch), branch) | branch<-branches]

    -- Add the reachable branches to the current branches while deleting the current branch
    newBranches = (next currBranch g) ++ [b |b <- branches, b /= currBranch]

    -- Add the node we checked to the explored list
    newExploredList = (head currBranch : exploredList)


-- | Section 5: Games
-- See ConnectFour.hs for more detail on  functions that might be helpful for your implementation.



-- | Section 5.1 Connect Four with a Twist



-- The function determines the score of a terminal state, assigning it a value of +1, -1 or 0:

-- Check if either player won the game and return the correct value, if neither won return 0
eval :: Game -> Int
eval game = if checkWin game maxPlayer then 1 else (if checkWin game minPlayer then (-1) else 0)



-- | The alphabeta function should return the minimax value using alphabeta pruning.
-- The eval function should be used to get the value of a terminal state.



-- Work out which player we are finding the best possible moves for then call the approprate value function for them
-- We start with alpha and beta as plus and minus 2 in lieu of infinity as described in the question
alphabeta:: Role -> Game -> Int
alphabeta player game
  | player == maxPlayer = maxValue [game] 2 (-2)
  | otherwise = minValue [game] 2 (-2)
  where


    -- First check if the first state in the game list is a terminal one and if so return the value
    -- If not we need to use another function to simulate the for loop described in the pseudocode so we can end it early to prune

    maxValue games a b
      | terminal (head games) && (length games == 1) = eval $ head games
      | otherwise = loopForMax games a b (-2)


    minValue games a b
      | terminal (head games) && (length games == 1) = eval $ head games
      | otherwise = loopForMin games a b 2


    -- These loops mimic the for loops at the end of maxValue and minValue in the pseudocode and use guards to terminate early
    -- in order to perform the pruning

    loopForMax [] a b v = v
    loopForMax (g:gs) a b v
      | newV >= b = newV
      | otherwise = loopForMax gs (max newV a) b newV
      where
        newV = max v (minValue (moves g minPlayer) a b)


    loopForMin [] a b v = v
    loopForMin (g:gs) a b v
      | newV <= a = newV
      | otherwise = loopForMin gs a (min newV b) newV
      where
        newV = min v (maxValue (moves g minPlayer) a b)





-- alphabeta player game
--   | player == maxPlayer = maxValue [game] (2) (-2)
--   | otherwise = minValue [game] (2) (-2)
--     where
--         maxValue gs a b
--             | terminal (head gs) && (length gs == 1) = eval (head gs)
--             | otherwise = maxVLoop gs a b (-2)

--         minValue gs a b
--             | terminal (head gs) && (length gs == 1) = eval (head gs)
--             | otherwise = minVLoop gs a b (2)
        
--         maxVLoop [] _ _ v = v
--         maxVLoop (x:xs) a b v
--             | v' >= b = v'
--             | otherwise = maxVLoop xs (max v' a) b v'
--             where v' = max v $ minValue (moves x maxPlayer) a b

    
--         minVLoop [] _ _ v = v
--         minVLoop (x:xs) a b v
--             | v' <= a = v'
--             | otherwise = minVLoop xs a (min v' b) v'
--             where v' = min v $ maxValue (moves x minPlayer) a b


-- | OPTIONAL!
-- You can try implementing this as a test for yourself or if you find alphabeta pruning too hard.
-- If you implement minimax instead of alphabeta, the maximum points you can get is 10% instead of 15%.
-- Note, we will only grade this function IF YOUR ALPHABETA FUNCTION IS EMPTY.
-- The minimax function should return the minimax value of the state (without alphabeta pruning).
-- The eval function should be used to get the value of a terminal state.
minimax:: Role -> Game -> Int
minimax player game
    | terminal game = eval game
    | player == maxPlayer = maximum [minimax (switch player) g | g <- moves game player]
    | otherwise = minimum [minimax (switch player) g | g <- moves game player]


{- Auxiliary Functions
-- Include any auxiliary functions you need for your algorithms below.
-- For each function, state its purpose and comment adequately.
-- Functions which increase the complexity of the algorithm will not get additional scores
-}


sizeOfGraph :: Graph -> Int
sizeOfGraph g = floor $ sqrt $ fromIntegral (length g )
