module Eval2
  ( eval
  , Env
  )
where

import           AST
import           Monads
import qualified Data.Map.Strict               as M
import           Data.Strict.Tuple
import           Control.Monad                  ( liftM
                                                , ap
                                                )

-- Entornos
type Env = M.Map Variable Int

-- Entorno nulo
initEnv :: Env
initEnv = M.empty

-- Mónada estado, con manejo de errores
newtype StateError a =
  StateError { runStateError :: Env -> Either Error ( Pair a Env) }


-- Para calmar al GHC
instance Functor StateError where
  fmap = liftM

instance Applicative StateError where
  pure  = return
  (<*>) = ap

-- Ejercicio 2.a: Dar una instancia de Monad para StateError:
instance Monad StateError where
  return x = StateError (\s -> Right (x :!: s))
  -- Si m falla, el error se propaga y f no se ejecuta;
  -- si no, f continúa con el valor y el estado que dejó m.
  m >>= f = StateError
    (\s -> case runStateError m s of
      Left  e          -> Left e
      Right (v :!: s') -> runStateError (f v) s'
    )

-- Ejercicio 2.b: Dar una instancia de MonadError para StateError:
instance MonadError StateError where
  throw e = StateError (\_ -> Left e)

-- Ejercicio 2.c: Dar una instancia de MonadState para StateError:
instance MonadState StateError where
  lookfor v = StateError
    (\s -> case M.lookup v s of
      Nothing -> Left UndefVar
      Just n  -> Right (n :!: s)
    )
  update v i = StateError (\s -> Right (() :!: M.insert v i s))

-- Ejercicio 2.d: Implementar el evaluador utilizando la monada StateError.
-- Evalua un programa en el estado nulo
eval :: Comm -> Either Error Env
eval p = case runStateError (stepCommStar p) initEnv of
  Left  e         -> Left e
  Right (_ :!: s) -> Right s

-- Evalua multiples pasos de un comando, hasta alcanzar un Skip
stepCommStar :: (MonadState m, MonadError m) => Comm -> m ()
stepCommStar Skip = return ()
stepCommStar c    = stepComm c >>= \c' -> stepCommStar c'

-- Evalua un paso de un comando (semántica small-step del TP1)
stepComm :: (MonadState m, MonadError m) => Comm -> m Comm
-- Skip es una configuración final: stepCommStar nunca lo pasa a stepComm.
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
-- Las variables no definidas producen UndefVar (lo resuelve lookfor) y la
-- división por cero produce DivByZero.
-- Por indicación de la cátedra, sin las extensiones ++ y -- (VarInc / VarDec).
evalExp :: (MonadState m, MonadError m) => Exp a -> m a
-- Int
evalExp (Const n    ) = return n
evalExp (Var   x    ) = lookfor x
evalExp (UMinus e   ) = do
  n <- evalExp e
  return (negate n)
evalExp (Plus  e0 e1) = evalBin (+) e0 e1
evalExp (Minus e0 e1) = evalBin (-) e0 e1
evalExp (Times e0 e1) = evalBin (*) e0 e1
evalExp (Div   e0 e1) = do
  n0 <- evalExp e0
  n1 <- evalExp e1
  if n1 == 0 then throw DivByZero else return (div n0 n1)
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
evalBin
  :: (MonadState m, MonadError m) => (a -> a -> b) -> Exp a -> Exp a -> m b
evalBin op e0 e1 = do
  v0 <- evalExp e0
  v1 <- evalExp e1
  return (op v0 v1)

