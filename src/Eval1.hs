module Eval1
  ( eval
  , Env
  )
where

import           AST
import           Monads
import qualified Data.Map.Strict               as M
import           Data.Maybe
import           Prelude                 hiding ( fst
                                                , snd
                                                )
import           Data.Strict.Tuple
import           Control.Monad                  ( liftM
                                                , ap
                                                )

-- Entornos
type Env = M.Map Variable Int

-- Entorno nulo
initEnv :: Env
initEnv = M.empty

-- Mónada estado
newtype State a = State { runState :: Env -> Pair a Env }

instance Monad State where
  return x = State (\s -> (x :!: s))
  m >>= f = State (\s -> let (v :!: s') = runState m s in runState (f v) s')

-- Para calmar al GHC
instance Functor State where
  fmap = liftM

instance Applicative State where
  pure  = return
  (<*>) = ap

instance MonadState State where
  lookfor v = State (\s -> (lookfor' v s :!: s))
    where lookfor' v s = fromJust $ M.lookup v s
  update v i = State (\s -> (() :!: update' v i s)) where update' = M.insert

-- Ejercicio 1.b: Implementar el evaluador utilizando la monada State

-- Evalua un programa en el estado nulo
eval :: Comm -> Env
eval p = snd (runState (stepCommStar p) initEnv)

-- Evalua multiples pasos de un comando, hasta alcanzar un Skip
stepCommStar :: MonadState m => Comm -> m ()
stepCommStar Skip = return ()
stepCommStar c    = stepComm c >>= \c' -> stepCommStar c'

-- Evalua un paso de un comando (semántica small-step del TP1)
stepComm :: MonadState m => Comm -> m Comm
-- Skip es una configuración final: stepCommStar nunca lo pasa a stepComm,
-- pero lo dejamos definido para que la función sea total.
stepComm Skip                 = return Skip
stepComm (Let x e           ) = do
  n <- evalExp e
  update x n
  return Skip
stepComm (Seq Skip c1       ) = return c1
stepComm (Seq c0   c1       ) = do
  c0' <- stepComm c0
  return (Seq c0' c1)
stepComm (IfThenElse b c0 c1) = do
  bv <- evalExp b
  return (if bv then c0 else c1)
-- repeat c until b  ~>  c ; if b then skip else repeat c until b
stepComm r@(Repeat b c      ) = return (Seq c (IfThenElse b Skip r))

-- Evalua una expresion (semántica big-step del TP1)
-- Los operadores binarios evalúan primero el operando izquierdo y después el
-- derecho, propagando el estado de uno al otro a través de la mónada.
-- Por indicación de la cátedra, los evaluadores se hacen sobre el lenguaje sin
-- las extensiones ++ y -- (VarInc / VarDec), que el parser no reconoce.
evalExp :: MonadState m => Exp a -> m a
-- Int
evalExp (Const n    ) = return n
evalExp (Var   x    ) = lookfor x
evalExp (UMinus e   ) = do
  n <- evalExp e
  return (negate n)
evalExp (Plus  e0 e1) = evalBin (+) e0 e1
evalExp (Minus e0 e1) = evalBin (-) e0 e1
evalExp (Times e0 e1) = evalBin (*) e0 e1
evalExp (Div   e0 e1) = evalBin div e0 e1
-- Bool
evalExp BTrue         = return True
evalExp BFalse        = return False
evalExp (Lt  e0 e1  ) = evalBin (<) e0 e1
evalExp (Gt  e0 e1  ) = evalBin (>) e0 e1
evalExp (Eq  e0 e1  ) = evalBin (==) e0 e1
evalExp (NEq e0 e1  ) = evalBin (/=) e0 e1
evalExp (And p0 p1  ) = evalBin (&&) p0 p1
evalExp (Or  p0 p1  ) = evalBin (||) p0 p1
evalExp (Not p      ) = do
  b <- evalExp p
  return (not b)

-- Evalua los dos operandos de izquierda a derecha y combina los resultados
evalBin :: MonadState m => (a -> a -> b) -> Exp a -> Exp a -> m b
evalBin op e0 e1 = do
  v0 <- evalExp e0
  v1 <- evalExp e1
  return (op v0 v1)

