module Main (main) where

import Example.SelfLib (inRange)

main :: IO ()
main = print (inRange 0 10 5)
