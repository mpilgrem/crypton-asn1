{-# LANGUAGE LambdaCase #-}

{- |
Module      : Data.ASN1.Parse
License     : BSD-style
Copyright   : (c) 2010-2013 Vincent Hanquez <vincent@snarc.org>
Stability   : experimental
Portability : unknown

A monadic parser combinator for a stream of ASN.1 items.
-}

module Data.ASN1.Parse
  ( ParseASN1
    -- * Run 'ParseASN1'
  , runParseASN1State
  , runParseASN1
  , throwParseError
    -- * Combinators
  , onNextContainer
  , onNextContainerMaybe
  , getNextContainer
  , getNextContainerMaybe
  , getNext
  , getNextMaybe
  , hasNext
  , getObject
  , getMany
  ) where

import           Control.Applicative ( Alternative (..) )
import           Control.Arrow ( first )
import           Control.Monad ( liftM2 )
import           Data.ASN1.Types
                   ( ASN1 (..), ASN1ConstructionType (..), ASN1Object (..) )
import           Data.ASN1.Stream ( getConstructedEnd )

-- | Type representing a parser combinator for a stream of ASN.1 items.
newtype ParseASN1 a = P { runP :: Stream -> Either String (a, Stream) }

-- | The items a parser sees.
--
-- At the top level, and after 'getObject', they are a list. Inside a
-- container that 'onNextContainer' or 'onNextContainerMaybe' parses in
-- place, they are the items of the enclosing stream up to the 'End' that
-- closes the container: the count is the number of 'Start's read since the
-- container began less the number of 'End's, and the container ends at an
-- 'End' read when it is 0 (or at the end of the list). This is the list that
-- 'getConstructedEnd' copies out, without copying it.
data Stream
  = Items [ASN1]
  | InContainer [ASN1] !Int

-- | The items as a list.
items :: Stream -> [ASN1]
items (Items xs) = xs
items (InContainer xs open) = fst (getConstructedEnd open xs)

-- | The next item, and the stream after it.
next :: Stream -> Maybe (ASN1, Stream)
next (Items []) = Nothing
next (Items (x : xs)) = Just (x, Items xs)
next (InContainer [] _) = Nothing
next (InContainer (x : xs) open) = case x of
  Start _ -> Just (x, InContainer xs (open + 1))
  End _
    | open == 0 -> Nothing
    | otherwise -> Just (x, InContainer xs (open - 1))
  _ -> Just (x, InContainer xs open)
{-# INLINE next #-}

-- | The stream after a construction whose 'Start' has been read, the rest
-- of whose items are given.
afterConstruction :: Stream -> [ASN1] -> Stream
afterConstruction (Items _) rest = Items (snd (getConstructedEnd 0 rest))
afterConstruction (InContainer _ open) rest =
  -- The construction's End comes before the End of the enclosing container
  -- (if any), and leaves the count as it was before its Start.
  InContainer (snd (getConstructedEnd 0 rest)) open

instance Functor ParseASN1 where
  fmap f m = P (fmap (first f) . runP m)
  {-# INLINE fmap #-}

instance Applicative ParseASN1 where
  pure a = P $ \s -> Right (a, s)
  {-# INLINE pure #-}

  (<*>) mf ma = P $ \s ->
    case runP mf s of
      Left err      -> Left err
      Right (f, s2) ->
        case runP ma s2 of
          Left err      -> Left err
          Right (a, s3) -> Right (f a, s3)
  {-# INLINE (<*>) #-}

instance Monad ParseASN1 where
  return = pure

  (>>=) m1 m2 = P $ \s ->
    case runP m1 s of
      Left err      -> Left err
      Right (a, s2) -> runP (m2 a) s2
  {-# INLINE (>>=) #-}

instance Alternative ParseASN1 where
  empty = P $ \_ -> Left "empty Alternative"

  (<|>) m1 m2 = P $ \s ->
    case runP m1 s of
      Left _        -> runP m2 s
      Right (a, s2) -> Right (a, s2)
  {-# INLINE (<|>) #-}

instance MonadFail ParseASN1 where
  fail = throwParseError

-- | Run the given parse monad over the given list of ASN.1 items. Returns the
-- result and a list of the ASN.1 items remaining in the stream (if successful).
runParseASN1State :: ParseASN1 a -> [ASN1] -> Either String (a, [ASN1])
runParseASN1State f list = case runP f (Items list) of
  Left err          -> Left err
  Right (result, s) -> Right (result, items s)

-- | Run the given parse monad over the given list of ASN.1 items and returns
-- the result (if successful).
--
-- If ASN.1 items remain in the stream after doing so, returns an error.
runParseASN1 :: ParseASN1 a -> [ASN1] -> Either String a
runParseASN1 f list = runP f (Items list) >>= complete

-- | The result of a parser that has read all of its items, or the error of
-- 'runParseASN1' for the items left.
complete :: (a, Stream) -> Either String a
complete (result, s) = case next s of
  Nothing -> Right result
  Just _  -> Left ("runParseASN1: remaining state " ++ show (items s))
{-# INLINE complete #-}

-- | Throw a parse error.
throwParseError ::
     String
     -- ^ Error message.
  -> ParseASN1 a
throwParseError err = P $ \_ -> Left err

-- | Run the parse monad over the elements of the next container of specified
-- type. Throws an error if there is no next container of the specified type.
onNextContainer :: ASN1ConstructionType -> ParseASN1 a -> ParseASN1 a
onNextContainer ty f = P $ \s -> case next s of
  Nothing -> Left "empty"
  Just (item, s')
    | item == Start ty -> inContainer f s s' >>= \(r, s'') -> Right (r, s'')
    | otherwise -> Left "not an expected container"

-- | As for 'onNextContainer', except that it does not throw an error if there
-- is no next container of the specified type.
onNextContainerMaybe ::
     ASN1ConstructionType
  -> ParseASN1 a
  -> ParseASN1 (Maybe a)
onNextContainerMaybe ty f = P $ \s -> case next s of
  Just (item, s')
    | item == Start ty -> inContainer f s s' >>= \(r, s'') -> Right (Just r, s'')
  _ -> Right (Nothing, s)

-- | Run a parser over the items of the container whose 'Start' has just been
-- read, in place: s is the stream before the 'Start' and s' after it. On
-- success, the stream continues after the container's 'End'.
inContainer :: ParseASN1 a -> Stream -> Stream -> Either String (a, Stream)
inContainer f s s' = case runP f (InContainer rest 0) of
  Left err -> Left err
  Right (result, inner) -> case next inner of
    Just _ -> Left ("runParseASN1: remaining state " ++ show (items inner))
    Nothing -> Right (result, continue inner)
 where
  rest = case s' of
    Items xs         -> xs
    InContainer xs _ -> xs
  -- The parser read up to the container's End (or the end of the list): the
  -- stream continues after it, without looking for it again. If it ended on
  -- a list of its own (after 'getObject'), look for the End.
  continue (InContainer ys 0) = case s of
    Items _          -> Items (drop 1 ys)
    InContainer _ open -> InContainer (drop 1 ys) open
  continue _ = afterConstruction s rest

-- | Get the next container of the specified type and return a list of all its
-- ASN.1 elements. Throws a parse error if there is no next container of the
-- specified type.
getNextContainer :: ASN1ConstructionType -> ParseASN1 [ASN1]
getNextContainer ty = P $ \s -> case next s of
  Nothing -> Left "empty"
  Just (item, s')
    | item == Start ty -> Right (container s s')
    | otherwise -> Left "not an expected container"

-- | As for 'getNextContainer', except that it does not throw an error if there
-- is no next container of the specified type.
getNextContainerMaybe :: ASN1ConstructionType -> ParseASN1 (Maybe [ASN1])
getNextContainerMaybe ty = P $ \s -> case next s of
  Just (item, s')
    | item == Start ty -> let (list, s'') = container s s' in Right (Just list, s'')
  _ -> Right (Nothing, s)

-- | The items of the container whose 'Start' has just been read (s before
-- it, s' after it), and the stream after its 'End'.
container :: Stream -> Stream -> ([ASN1], Stream)
container s s' =
  let rest = case s' of
        Items xs         -> xs
        InContainer xs _ -> xs
  in  (fst (getConstructedEnd 0 rest), afterConstruction s rest)

-- | Get the next ASN.1 item in a stream of ASN.1 items.
getNext :: ParseASN1 ASN1
getNext = P $ \s -> case next s of
  Nothing         -> Left "empty"
  Just (item, s') -> Right (item, s')

-- | Applies the given function to the next ASN.1 item in a stream of ASN.1
-- items, if there is one.
getNextMaybe :: (ASN1 -> Maybe a) -> ParseASN1 (Maybe a)
getNextMaybe f = P $ \s -> case next s of
  Nothing -> Right (Nothing, s)
  Just (item, s') -> case f item of
    Nothing -> Right (Nothing, s)
    result  -> Right (result, s')

-- | Are there any more ASN.1 items in the stream?
hasNext :: ParseASN1 Bool
hasNext = P $ \s -> case next s of
  Nothing -> Right (False, s)
  Just _  -> Right (True, s)

-- | Get the object from the next ASN.1 item in a stream of ASN.1 items.
-- Throws a parse error if the object cannot be obtained from the item.
getObject :: ASN1Object a => ParseASN1 a
getObject = P $ \s -> case fromASN1 (items s) of
  Left err             -> Left err
  Right (object, rest) -> Right (object, Items rest)

-- | Get many items from the stream until there are none left.
getMany :: ParseASN1 a -> ParseASN1 [a]
getMany getOne =
  hasNext >>= \case
    True -> liftM2 (:) getOne (getMany getOne)
    False -> pure []

{-# INLINE runParseASN1State #-}
{-# INLINABLE runParseASN1 #-}
{-# INLINE throwParseError #-}
{-# INLINABLE onNextContainer #-}
{-# INLINABLE onNextContainerMaybe #-}
{-# INLINE getNext #-}
{-# INLINE getNextMaybe #-}
{-# INLINE hasNext #-}
{-# INLINABLE getObject #-}
{-# INLINABLE getMany #-}
