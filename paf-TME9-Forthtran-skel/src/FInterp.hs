{-# LANGUAGE BangPatterns #-}

-- | L'interprète Forth.
module FInterp where

import System.IO (hFlush, stdout)

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except
import Control.Monad.Trans.State.Strict -- Forth est strict

import FState

-- | La transformer stack que l'on utilise.
type Forth = ExceptT FError (StateT FMachine IO) FValue

-- | pour injecter une validation dans la monade
hoistEither :: Applicative m => Either e a -> ExceptT e m a
hoistEither = ExceptT . pure

-- | pour injecter directement une erreur
hoistError :: Applicative m => e -> ExceptT e m a
hoistError err = hoistEither $ Left err

-- | pour injecter des opérations pures sur l'état
hoistPure :: (FMachine -> (ForthResult, FMachine)) -> Forth
hoistPure op = ExceptT $ StateT $ \fm -> return (op fm)

-- | pour débugger : affichage facultatif de la machine
showMachine :: Bool -> Forth
showMachine dbg = ExceptT $ StateT $ \fm -> do
  when dbg $ liftIO $ putStrLn (show fm)
  return (Right FNone, fm)

emitValue :: FValue -> String
emitValue FNone = ""
emitValue (FChar c) = [c]
emitValue (FString s) = s
emitValue v = show v

isIfMarker :: FInstr -> Bool
isIfMarker (FWord "IF") = True
isIfMarker (FPrim IFP) = True
isIfMarker _ = False

isElseMarker :: FInstr -> Bool
isElseMarker (FWord "ELSE") = True
isElseMarker (FPrim ELSEP) = True
isElseMarker _ = False

isThenMarker :: FInstr -> Bool
isThenMarker (FWord "THEN") = True
isThenMarker (FPrim THENP) = True
isThenMarker _ = False

-- | Découpe le programme courant selon la structure IF / ELSE / THEN.
--   Le résultat est : branche then, branche else optionnelle, suite du programme.
splitConditional :: FProgram -> Either FError (FProgram, Maybe FProgram, FProgram)
splitConditional = go 0 [] [] False
  where
    go :: Int -> FProgram -> FProgram -> Bool -> FProgram -> Either FError (FProgram, Maybe FProgram, FProgram)
    go _ _ _ _ [] = Left $ FErrMalformedConditional "missing THEN"
    go depth thens elses inElse (instr:rest)
      | isIfMarker instr = descend instr
      | isThenMarker instr =
          if depth == 0
            then Right (reverse thens, if inElse then Just (reverse elses) else Nothing, rest)
            else ascend instr
      | isElseMarker instr && depth == 0 =
          if inElse
            then Left $ FErrMalformedConditional "duplicate ELSE"
            else go depth thens elses True rest
      | otherwise = addInstr instr
      where
        addInstr i
          | inElse = go depth thens (i:elses) inElse rest
          | otherwise = go depth (i:thens) elses inElse rest
        descend i
          | inElse = go (depth + 1) thens (i:elses) inElse rest
          | otherwise = go (depth + 1) (i:thens) elses inElse rest
        ascend i
          | inElse = go (depth - 1) thens (i:elses) inElse rest
          | otherwise = go (depth - 1) (i:thens) elses inElse rest

execIf :: Bool -> Forth
execIf cond = do
  fm <- lift get
  case splitConditional (fProg fm) of
    Left err -> hoistError err
    Right (cons, mAlt, rest) -> do
      let chosen = if cond then cons else maybe [] id mAlt
      _ <- hoistPure (fsetProg (chosen <> rest))
      return FNone

-- | interprétation des primitives
interpPrim :: FPrimitive -> Forth
interpPrim POP = hoistPure fpop
interpPrim EMIT = do
  x <- hoistPure fpop
  liftIO $ putStr (emitValue x)
  liftIO $ hFlush stdout
  return FNone
interpPrim DUP = hoistPure fdup
interpPrim ADD = hoistPure fadd
interpPrim MUL = hoistPure fmul
interpPrim SUB = hoistPure fsub
interpPrim DIV = hoistPure fdivv
interpPrim FEQ = hoistPure feqv
interpPrim FLT = hoistPure flt
interpPrim FLE = hoistPure fle
interpPrim FGT = hoistPure fgt
interpPrim FGE = hoistPure fge
interpPrim IFP = do
  cond <- hoistPure fpop
  case cond of
    FBool b -> execIf b
    _ -> hoistError $ FErrTypeError "IF expects a boolean on top of stack"
interpPrim ELSEP = hoistError $ FErrUnexpectedMarker "ELSE"
interpPrim THENP = hoistError $ FErrUnexpectedMarker "THEN"

-- | interpretation des instructions
interpInstr :: FInstr -> Forth
interpInstr (FVal x) = hoistPure $ fpush x
interpInstr (FPrim prim) = interpPrim prim
interpInstr (FWord w) = hoistPure $ fword w
interpInstr (FDef w prog) = hoistPure $ fdef w prog

-- | gestion du compteur de programme (prochain instruction)
interpNext :: Bool -> Forth
interpNext dbg = do
  FNext instr <- hoistPure fnext
  showMachine dbg
  when dbg $ liftIO $ putStrLn $ "==> " <> show instr
  interpInstr instr

-- | Coeur de l'interprète (argument True = mode debug)
interpreter :: Bool -> Forth
interpreter dbg = ExceptT $ do
  x <- runExceptT $ interpNext dbg
  case x of
    Right _ -> runExceptT $ interpreter dbg
    Left FErrEmptyProgram -> do
      liftIO $ putStrLn " Ok."
      return (Right FNone)
    Left err -> do
      liftIO $ putStrLn $ " Ko. " <> show err
      return x

-- | Exécution du programme spécifié
execProg :: Bool -> FProgram -> Forth
execProg dbg prog = do
  _ <- hoistPure $ fload prog
  x <- interpreter dbg
  return x
