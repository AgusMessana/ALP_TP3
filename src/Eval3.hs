module Eval3
  ( eval
  , Env
  )
where

import           AST
import           Monads
import qualified Data.Map.Strict               as M
import           Data.Strict.Tuple
import           Data.List                      ( dropWhileEnd )
import           Control.Monad                 ( liftM
                                                , ap
                                                )

-- Entornos
type Env = M.Map Variable Int

-- Entorno nulo
initEnv :: Env
initEnv = M.empty

-- Ejercicio 3.a: Proponer una nueva m\'onada que
-- lleve una traza de ejecución (además de manejar errores y estado).
-- y dar su instancia de mónada. Llamarla |StateErrorTrace|.
--
-- Una computación recibe el estado inicial y, o bien falla con un error, o
-- bien devuelve el valor calculado, el estado final y la traza que produjo
-- (solo la parte de la traza generada por esa computación).
newtype StateErrorTrace a =
  StateErrorTrace { runStateErrorTrace :: Env -> Either Error (Pair a (Pair Env Trace)) }

instance Monad StateErrorTrace where
  return x = StateErrorTrace (\s -> Right (x :!: (s :!: "")))
  -- Si m falla, el error se propaga. Si no, f continúa con el valor y el
  -- estado que dejó m, y la traza final es la de m seguida de la de f.
  m >>= f = StateErrorTrace
    (\s -> case runStateErrorTrace m s of
      Left  e                  -> Left e
      Right (v :!: (s' :!: t)) -> case runStateErrorTrace (f v) s' of
        Left  e                    -> Left e
        Right (w :!: (s'' :!: t')) -> Right (w :!: (s'' :!: (t ++ t')))
    )

-- Recuerde agregar las siguientes instancias para calmar al GHC:
instance Functor StateErrorTrace where
  fmap = liftM

instance Applicative StateErrorTrace where
  pure  = return
  (<*>) = ap

-- Ejercicio 3.b: Resolver en Monad.hs


-- Ejercicio 3.c: Dar una instancia de MonadTrace para StateErrorTrace.
instance MonadTrace StateErrorTrace where
  addTrace t = StateErrorTrace (\s -> Right (() :!: (s :!: t)))

-- Ejercicio 3.d: Dar una instancia de MonadError para StateErrorTrace.
instance MonadError StateErrorTrace where
  throw e = StateErrorTrace (\_ -> Left e)

-- Ejercicio 3.e: Dar una instancia de MonadState para StateErrorTrace.
instance MonadState StateErrorTrace where
  lookfor v = StateErrorTrace
    (\s -> case M.lookup v s of
      Nothing -> Left UndefVar
      Just n  -> Right (n :!: (s :!: ""))
    )
  update v i = StateErrorTrace (\s -> Right (() :!: (M.insert v i s :!: "")))

-- Ejercicio 3.f: Implementar el evaluador utilizando la monada StateErrorTrace.
-- Evalua un programa en el estado nulo

-- Cada entrada de la traza termina en un espacio (ver stepComm), así que al
-- final se quita el espacio que sobra después de la última entrada.
eval :: Comm -> Either Error (Env, Trace)
eval p = case runStateErrorTrace (stepCommStar p) initEnv of
  Left  e                  -> Left e
  Right (_ :!: (s :!: t)) -> Right (s, dropWhileEnd (== ' ') t)

-- Evalua multiples pasos de un comando, hasta alcanzar un Skip
stepCommStar :: (MonadState m, MonadError m, MonadTrace m) => Comm -> m ()
stepCommStar Skip = return ()
stepCommStar c    = stepComm c >>= \c' -> stepCommStar c'

-- Evalua un paso de un comando (semántica small-step del TP1)
-- La traza registra, en orden, cada asignación ejecutada con el valor
-- asignado, con el formato del Ejercicio 9 del TP1. Por ejemplo:
--   x = 1; repeat x > 4 { x = x + 2 }   genera   "Let x 1 Let x 3 Let x 5"
stepComm :: (MonadState m, MonadError m, MonadTrace m) => Comm -> m Comm
-- Skip es una configuración final: stepCommStar nunca lo pasa a stepComm.
stepComm Skip                 = return Skip
stepComm (Let x e           ) = do
  n <- evalExp e
  update x n
  addTrace ("Let " ++ x ++ " " ++ show n ++ " ")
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
evalExp :: (MonadState m, MonadError m, MonadTrace m) => Exp a -> m a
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
  :: (MonadState m, MonadError m, MonadTrace m)
  => (a -> a -> b)
  -> Exp a
  -> Exp a
  -> m b
evalBin op e0 e1 = do
  v0 <- evalExp e0
  v1 <- evalExp e1
  return (op v0 v1)
