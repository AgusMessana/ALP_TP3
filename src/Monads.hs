module Monads where

import           AST

-- Clases de mónadas que proveen las operaciones necesarias
-- para implementar los evaluadores.

-- Clase para representar mónadas con estado de variables
class Monad m => MonadState m where
    -- Busca el valor de una variable
    lookfor :: Variable -> m Int
    -- Cambia el valor de una variable
    update :: Variable -> Int -> m ()

-- Clase para representar mónadas que lanzan errores
class Monad m => MonadError m where
    -- Lanza un error
    throw :: Error -> m a

-- Ejercicio 3.b: Dar una clase que provea las operaciones necesarias para
-- llevar la traza de ejecución. Llamela MonadTrace.
-- Clase para representar mónadas que llevan una traza de ejecución
class Monad m => MonadTrace m where
    -- Agrega un mensaje al final de la traza
    addTrace :: Trace -> m ()
