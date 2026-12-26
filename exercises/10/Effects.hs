-- vim: set fdm=marker:
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
-- cover all cases!
{-# OPTIONS_GHC -fwarn-incomplete-patterns #-}
-- warn about incomplete patterns v2
{-# OPTIONS_GHC -fwarn-incomplete-uni-patterns #-}
-- write all your toplevel signatures!
{-# OPTIONS_GHC -fwarn-missing-signatures #-}
-- use different names!
{-# OPTIONS_GHC -fwarn-name-shadowing #-}
-- use all your pattern matches!
{-# OPTIONS_GHC -fwarn-unused-matches #-}

{-# HLINT ignore "Unused LANGUAGE pragma" #-}
{- HLINT ignore "Use <$>" -}
{- HLINT ignore "Avoid lambda" -}
{- HLINT ignore "Redundant lambda" -}

module Effects where

import Prelude hiding (traverse, (*>), (<*), (<*>))

-- TODO:
-- mention exam form
-- mention kinds (values/types/kinds diagram, ghci `:i` && `:k`)
-- {Functor}, {Applicative}, {Monad}
-- bind as "effectful application" / "programmable semicolon"
-- (or kleisli arrows as "effectful composition")
-- why do we need them in the first place?
-- get from {IO}+{Parser} to bind
-- show {fmap} and {liftA2} from bind
-- {do} via bind
-- for more info on parsers (implementation and origin):
-- https://www.cs.nott.ac.uk/~pszgmh/monparsing.pdf
-- type classes - https://wiki.haskell.org/Typeclassopedia
-- explain {State}
-- {State} example with counter

funkciq :: (Show a) => (Show b) => a -> b
funkciq = undefined

-- Functor:
-- fmap     ::  (a -> b) -> (f a -> f b)

-- fmap (+) ::  (Integer -> (Integer -> Integer)) -> (f Integer -> f (Integer -> Integer))
--
-- ? (+) :: (Integer -> (Integer -> Integer)) -> (f Integer -> f Integer -> f Integer)

-- Applicative (Functor)
-- ap
-- (<*>) :: f (a -> b) -> (f a -> f b)

apMaybe :: Maybe (a -> b) -> Maybe a -> Maybe b
apMaybe (Just f) (Just x) = Just $ f x
apMaybe _ _ = Nothing

-- (<$>) = fmap
-- (<*>) ::              f (a -> b) -> (f a -> f b)
--                     /
-- fmap  ::   (a -> b)              -> (f a -> f b)
-- pure  :: a -> f a

myApplicativeFmap :: (Applicative f) => (a -> b) -> (f a -> f b)
myApplicativeFmap = (<*>) . pure

-- f (a ->     b)    -> f a -> f     b
-- f (a -> (b -> c)) -> f a -> f (b -> c)

maybeDiv2 :: Integer -> Maybe Integer
maybeDiv2 x =
  if even x
    then Just $ x `div` 2
    else Nothing

-- >>> maybeDiv2 >>= maybeDiv2 8
-- Just (Just 2)

-- f (f a) -> f a
-- concat :: [[a]] -> [a]

-- fmap  :: (a -> b) -> (f a -> f b)
-- fmap  :: (a -> b) -> f a -> f b
-- fmap  :: f a -> (a ->   b) -> f b
-- (>>=) :: m a -> (a -> m b) -> m b -- bind

{-

class Functor f where
  fmap :: (a -> b) -> (f a -> f b)

class Functor f => Applicative f where
  pure :: a -> f a
  (<*>) :: f (a -> b) -> (f a -> f b)

class Applicative m => Monad m where
  -- join :: m (m a) -> m a
  (>>=) :: m a -> (a -> m b) -> m b

-}

iox :: IO ()
iox = do
  a <- getChar
  () <- putChar a
  () <- putChar a
  pure ()

iox' :: IO ()
iox' =
  getChar >>= \a ->
  putChar a >>= \() ->
  putChar a >>= \() ->
  pure ()

maybeDiv8 :: Integer -> Maybe Integer
maybeDiv8 n = do
  n2 <- maybeDiv2 n
  n4 <- maybeDiv2 n2
  maybeDiv2 n4

---

newtype State s a = MkState {runState :: s -> (s, a)}

-- TASK:
-- Ways to run state actions
-- Below are a few different convenience functions to run state actions.
-- They will be used in examples below

-- TASK:
-- Convenient synonym to flip the arguments to runState, so that you can specify the initial state first.

usingState :: s -> State s a -> (s, a)
usingState = undefined

-- TASK:
-- Convenient way to run a state action, only returning the final value and discarding the state.

evalUsingState :: s -> State s a -> a
evalUsingState = undefined

-- TASK:
-- Convenient way to run a state action, only returning the final state and discarding the value.

execUsingState :: s -> State s a -> s
execUsingState = undefined

-- Below are a few different "primitive" state actions.
-- Once you have get+put+monadic interface you don't really need to (and you should not) use the constructor of State anymore

-- TASK:
-- Get the current state

-- >>> evalUsingState 5 get
-- 5

get :: State s s
get = undefined

-- TASK:
-- Replace the current state

-- >>> execUsingState 5 $ put 13
-- 13

put :: s -> State s ()
put = undefined

-- TASK:
-- Modify the current state

-- >>> execUsingState 5 $ modify (*13)
-- 65

modify :: (s -> s) -> State s ()
modify = undefined

-- TASK:
-- > bracketState before after act
-- Execute before, run act, execute after
-- The idea here is to have a safe pattern to safely locally modify the state for only a single expression
-- so that you can't forget to call the cleanup function (after).

-- >>> usingState 5 $ bracketState (modify (+13)) (modify (subtract 13)) get
-- (5,18)

bracketState :: State s () -> State s () -> State s a -> State s a
bracketState = undefined

-- TASK:
-- Make {State} an instance of {Functor}
-- HINT:
-- Use let bindings

-- >>> usingState 8 $ fmap (+5) get
-- (8,13)
-- >>> usingState 8 $ fmap (const "ignoring the () that put returns") $ put 13
-- (13,"ignoring the () that put returns")

instance Functor (State s) where
  fmap :: (a -> b) -> State s a -> State s b
  fmap = undefined

-- TASK:
-- Make {State} an instance of {Applicative}

-- >>> evalUsingState undefined $ pure 'a'
-- 'a'

-- >>> evalUsingState 5 $ liftA2 (+) get get
-- 10
-- >>> evalUsingState 5 $ liftA2 (\_ y -> y * 10) (put 10) get
-- 100
-- >>> usingState 5 $ liftA2 (\x _ -> x) get (put 13)
-- (13,5)

instance Applicative (State s) where
  -- We want the action that uses *no* state, and simply returns the given value.
  pure :: a -> State s a
  pure = undefined

  -- We want to sequence these actions left-to-right, i.e. first run the first action, then use its state for the second action,
  -- then combine their results using the provided function.
  -- HINT: use let bindings
  liftA2 :: (a -> b -> c) -> State s a -> State s b -> State s c
  liftA2 = undefined

-- TASK:
-- Some very convenient {Applicative} operators

-- Execute two actions, ignoring the result of the second one.
(<*) :: (Applicative f) => f a -> f b -> f a
(<*) = undefined

infixl 4 <*

-- Execute two actions, ignoring the result of the first one.

-- >>> usingState 5 $ put 13 *> get
-- (13,13)
-- >>> Nothing *> Just 5
-- Nothing

(*>) :: (Applicative f) => f a -> f b -> f b
(*>) = undefined

infixl 4 *>

-- TASK:
-- Use the applicative functions and {State} to calculate the average for a list.

-- >>> calcAvg [1, 2, 3, 4]
-- 2.5

calcAvg :: [Int] -> Double
calcAvg = undefined
 where
  -- recursive go through the list, modifying the state at each element
  go :: [Int] -> State (Int, Int) ()
  go = undefined

instance Monad (State s) where
  (>>=) :: State s a -> (a -> State s b) -> State s b
  -- HINT: use let bindings
  (>>=) = undefined

-- TASK:
-- An effectful "map" - notice the similarities with
-- map :: (a -> b) -> [a] -> [b]
-- We're going through the list, "executing" all the actions in order and collecting the results.

-- >>> traverse Just [1,2,3]
-- Just [1,2,3]
-- >>> traverse (\x -> if even x then Just x else Nothing) [1,2,3]
-- Nothing
-- >>> traverse (\x -> if even x then Just x else Nothing) [2,4,6]
-- Just [2,4,6]
-- >>> execUsingState 0 $ traverse put [1,2,3]
-- 3
-- >>> execUsingState 0 $ traverse (\x -> modify (+x)) [1,2,3]
-- 6

traverse :: (Applicative m) => (a -> m b) -> [a] -> m [b]
traverse = undefined

-- TASK:
-- We'll be implementing an interpreter for a small language with two parts - a pure *expression* language and imperative top level statements to execute, top-to-bottom.

-- A variable can be any string. In reality some strings won't occur, such as "".
-- When looking up variables, if they don't exist, use a default value of 0 (woo golang).
type Var = String

-- We'll have only two kinds of top-level statements - printing a variables value, and binding a variable to an expression.
data Statement
  = -- | print the value of the given variable
    Print Var
  | -- | set the given variable to have an expression as a value, e.g. x = 5 + 30
    Bind Var Expr
  deriving (Show, Read)

-- Our expressions are similarly simple.
data Expr
  = -- | numbers
    Val Integer
  | -- | variables
    Var Var
  | -- | let bindings, like in haskell/scheme, i.e. bind the given variable to the given expression for the scope of the other expression
    Let Var Expr Expr
  | -- | add two values, so we have at least some operation to execute
    Add Expr Expr
  deriving (Show, Read)

-- A program is simply a list of statements.
-- You can imagine that these live in some file
type Program = [Statement]

-- We first need to be able to evaluate the pure part of our language.
-- To that end, we introduce an environment which we will keep as part of our state.
-- CONVENTION:
-- We'll always push new variables at the front, and we'll always stop on the first occurence of a variable when looking for it (this is what lookup does)
type Env = [(Var, Expr)]

-- TASK:
-- Extend the current environment with the given variable + expr combination

-- >>> execUsingState [] $ extendEnv "x" (Val 5)
-- [("x",Val 5)]
-- >>> execUsingState [("y", Add (Val 5) (Var "x"))] $ extendEnv "x" (Val 5)
-- [("x",Val 5),("y",Add (Val 5) (Var "x"))]

extendEnv :: Var -> Expr -> State Env ()
extendEnv = undefined

-- TASK:
-- Remove the top-most binding from the environment

-- >>> execUsingState [] popEnv
-- []
-- >>> execUsingState [("x", Val 13)] popEnv
-- []
-- >>> execUsingState [("x", Val 13), ("y", Val 42)] popEnv
-- [("y",Val 42)]

popEnv :: State Env ()
popEnv = undefined

-- TASK:
-- Look up the given variable in the current environment.
-- You can use
-- lookup :: String -> [(String, Expr)] -> Maybe Expr
-- for the pure part of this function

-- >>> evalUsingState [("x",Val 5)] $ lookupEnv "x"
-- Just (Val 5)
-- >>> evalUsingState [] $ lookupEnv "x"
-- Nothing
-- >>> evalUsingState [("x", Val 13), ("x",Val 5)] $ lookupEnv "x"
-- Just (Val 13)

lookupEnv :: Var -> State Env (Maybe Expr)
lookupEnv = undefined

-- TASK:
-- Evaluation is then done in the state monad, holding an environment as a state.

-- >>> evalUsingState [] $ eval (Val 5)
-- 5
-- >>> evalUsingState [] $ eval (Var "x")
-- 0
-- >>> evalUsingState [("x", Val 13)] $ eval (Var "x")
-- 13
-- >>> evalUsingState [("x", Add (Val 5) (Var "y")), ("y", Val 8)] $ eval (Var "x")
-- 13
-- >>> evalUsingState [("x", Add (Val 5) (Var "y")), ("y", Val 8)] $ eval (Add (Var "y") (Var "x"))
-- 21
-- >>> usingState [] $ eval (Let "x" (Val 5) (Var "x"))
-- ([],5)
-- >>> usingState [] $ eval (Let "x" (Let "y" (Val 13) (Var "y")) (Var "x"))
-- ([],13)

eval :: Expr -> State Env Integer
eval = undefined

-- Implementing let by sharing an environment with the global mutable one results in some wonky semantics - can you find them?

-- TASK:
-- Run a single statement.
-- We return (Maybe String) because we don't always have something to print - in the Bind case, we don't want to print anything.
-- If we don't find the variable we want to Print, we can instead print some warning about it being missing.
--
-- HINTS:
-- You can use
-- lookup :: String -> [(String, a)] -> Maybe a
-- to find things in the environment
--
-- Look at what functions you have for operating over `State`

-- >>> evalUsingState [] $ runStatement $ Print "x"
-- Just "x was not found!"
-- >>> evalUsingState [("x", Val 5)] $ runStatement $ Print "x"
-- Just "5"
-- >>> evalUsingState [("x", Add (Val 5) (Var "y")), ("y", Val 8)] $ runStatement $ Print "x"
-- Just "13"
-- >>> usingState [] $ runStatement $ Bind "x" (Val 5)
-- ([("x",Val 5)],Nothing)
-- >>> usingState [("y", Val 10)] $ runStatement $ Bind "x" (Val 5)
-- ([("x",Val 5),("y",Val 10)],Nothing)
-- >>> usingState [("x", Val 10)] $ runStatement $ Bind "x" (Val 5)
-- ([("x",Val 5),("x",Val 10)],Nothing)

runStatement :: Statement -> State Env (Maybe String)
runStatement = undefined

-- TASK:
-- Once we have evaluation and can run individual statements, we can then run our whole program. We will run printing "purely", by building a list of strings to output.
-- We have this function primarily for debugging purposes, as in most cases we won't be interested in our final environment after executing a program.
--
-- HINTS:
-- You'll need to actually run the state action you're building up, as we don't return a value in the State monad here.
-- Think about how to use traverse here

-- >>> runInState [Print "x"]
-- ([],["x was not found!"])
-- >>> runInState [Bind "x" (Val 5), Print "x"]
-- ([("x",Val 5)],["5"])
-- >>> runInState [Bind "x" (Val 5), Print "x", Bind "y" (Let "z" (Add (Var "x") (Val 5)) (Add (Var "z") (Var "x"))), Print "y"]
-- ([("y",Let "z" (Add (Var "x") (Val 5)) (Add (Var "z") (Var "x"))),("x",Val 5)],["5","15"])

runInState :: Program -> (Env, [String])
runInState = undefined

-- TASK:
-- We usually don't need the final environment, so we can implement a convenient synonym.

-- >>> run [Print "x"]
-- ["x was not found!"]
-- >>> run [Bind "x" (Val 5), Print "x"]
-- ["5"]
-- >>> run [Bind "x" (Val 5), Print "x", Bind "y" (Let "z" (Add (Var "x") (Val 5)) (Add (Var "z") (Var "x"))), Print "y"]
-- ["5","15"]

run :: Program -> [String]
run = undefined

-- TASK:
-- Much like fmap lifts a function to work over effectful values, (<*>) allows the function itself to be produced by an effectful value.
-- This function is actually used more often when introducing Applicative and is equivalent to liftA2

(<*>) :: (Applicative f) => f (a -> b) -> f a -> f b
(<*>) = undefined

infixl 4 <*>

-- TASK:
-- You can implement an arbitrary liftAn using only liftA2/(<*>) (it's easier with (<*>))

liftA3 :: (Applicative f) => (a -> b -> c -> d) -> f a -> f b -> f c -> f d
liftA3 = undefined

-- TASK:
-- This function should be equivalent to (>>=), given all the other constraints.

join :: (Monad m) => m (m a) -> m a
join = undefined

-- don't use (>>=) or do-syntax to implement this
bindWithJoin :: (Monad m) => m a -> (a -> m b) -> m b
bindWithJoin = undefined

-- TASK:
-- Effectful composition - like (.) but with actions

(<=<) :: (Monad m) => (b -> m c) -> (a -> m b) -> a -> m c
(<=<) = undefined
