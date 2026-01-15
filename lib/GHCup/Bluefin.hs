{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}

module GHCup.Bluefin where

import Bluefin.Internal hiding (runConstEffect)
import Bluefin.Internal.DslBuilderEffects
import Bluefin.Compound
import Control.Monad.Reader
import Control.Monad.Catch
import Control.Monad.IO.Unlift

data Pair h1 h2 (e :: Effects) = MkPair (h1 e) (h2 e)

instance Handle (Pair h1 h2) where
  handleImpl = error "implement handleImpl"

type family ProductHandles hs where
  ProductHandles '[] = ConstEffect ()
  ProductHandles (h : hs) = Pair h (ProductHandles hs)

newtype EffHandles hs es r =
  MkEffHandles (DslBuilderEffects (ProductHandles hs) es r)

deriving instance Handle (ProductHandles hs) => Functor (EffHandles hs es)
deriving instance Handle (ProductHandles hs) => Applicative (EffHandles hs es)
deriving instance Handle (ProductHandles hs) => Monad (EffHandles hs es)

instance MonadReader r (EffHandles (ConstEffect r : hs) es) where

instance {-# OVERLAPS #-} MonadFail (EffHandles hs es) => MonadFail (EffHandles (h : hs) es) where

instance {-# OVERLAPS #-} MonadFail (EffHandles (IOE : hs) es) where

instance {-# OVERLAPS #-} MonadIO (EffHandles hs es) => MonadIO (EffHandles (h : hs) es) where

instance {-# OVERLAPS #-} MonadIO (EffHandles (IOE : hs) es) where

instance {-# OVERLAPS #-} MonadCatch (EffHandles hs es) =>
 MonadCatch (EffHandles (h : hs) es) where

instance {-# OVERLAPS #-} MonadCatch (EffHandles (IOE : hs) es) where

instance {-# OVERLAPS #-} MonadThrow (EffHandles hs es) =>
 MonadThrow (EffHandles (h : hs) es) where

instance {-# OVERLAPS #-} MonadThrow (EffHandles (IOE : hs) es) where

instance {-# OVERLAPS #-} MonadMask (EffHandles hs es) =>
 MonadMask (EffHandles (h : hs) es) where

instance {-# OVERLAPS #-} MonadMask (EffHandles (IOE : hs) es) where

instance {-# OVERLAPS #-} MonadUnliftIO (EffHandles hs es) =>
 MonadUnliftIO (EffHandles (h : hs) es) where

instance {-# OVERLAPS #-} MonadUnliftIO (EffHandles (IOE : hs) es) where

runConstEffect ::
  a ->
  EffHandles (ConstEffect a : hs) es r ->
  EffHandles hs es r
runConstEffect a (MkEffHandles m) = MkEffHandles $ do
  dslBuilderEffects $ \hs -> do
    runDslBuilderEffects
      (mapHandle (MkPair (MkConstEffect a) hs))
      (useImplDslBuilderEffects m)

runConstEffectIOE ::
  a ->
  (forall es. EffHandles [ConstEffect a, IOE] es r) ->
  IO r
runConstEffectIOE a m = runEff_ $ \io -> do
  case runConstEffect a m of
    MkEffHandles m' ->
      runDslBuilderEffects
        (MkPair (mapHandle io) (MkConstEffect ()))
        m'

flipRunConstEffectIOE ::
  (forall es. EffHandles [ConstEffect a, IOE] es r) ->
  a ->
  IO r
flipRunConstEffectIOE k a = runConstEffectIOE a k
