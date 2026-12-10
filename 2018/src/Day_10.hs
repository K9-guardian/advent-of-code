{-# LANGUAGE NamedFieldPuns #-}

module Day_10 where

import Text.Parsec
import Text.Parsec.String
import Util

data Point = Point
  { position :: (Int, Int),
    velocity :: (Int, Int)
  }
  deriving (Show)

parsePoint :: Parser Point
parsePoint = do
  _ <- string "position=<" *> spaces
  xPosition <- integer
  _ <- string "," *> spaces
  yPosition <- integer
  _ <- string "> velocity=<" *> spaces
  xVelocity <- integer
  _ <- string "," *> spaces
  yVelocity <- integer
  _ <- string ">"
  return Point {position = (xPosition, yPosition), velocity = (xVelocity, yVelocity)}

input :: IO (Either ParseError [Point])
input = mapM (parse parsePoint "") . lines <$> readFile "input/d10.txt"

-- kind of weird - we want to simulate the points and print a message? how are we gonna simulate 100k x 100k
-- velocity is small for all the points
-- from inspection seems like between the pos/vel there's always 2 pos 2 neg?
-- it seems like the points are all converging towards the center
-- this puzzle was prob made by creating the message at the start and moving points outwards?
-- so maybe we first simulate until we have less of a bounding box to display
-- the vel matches the coords actually - seems to be the first digit
-- i think we start with 10k seconds
--
-- message is still huge - maybe we can look at segments of it? like 100x100 sections
-- maybe we iterate until the bounding box is minimized.
-- ... i want to just write a loop holy shit, i actually hate this language

p1 :: [Point] -> Int
p1 points = length (traceMsg "endPoints" endPoints)
  where
    endPoints = [(fst position + time * fst velocity,
                  snd position + time * snd velocity)
                 | Point {position, velocity} <- points]
    time = 10000

main :: IO ()
main = do
  either (error . show) (print . p1) =<< input
  -- either (error . show) (print . p2) =<< input
