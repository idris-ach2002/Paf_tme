-- | Représentation pure de l'état de la machine Forth.
--
--   Ce module ne réalise aucun effet de bord : il décrit uniquement la
--   pile, le programme courant et les opérations élémentaires sur cet état.
module FState where

import Data.Map (Map)
import qualified Data.Map as M

import Data.Sequence (Seq (..))
import qualified Data.Sequence as S

-- | Utilitaires

-- | plus court à écrire
mkSeq :: [a] -> Seq a
mkSeq = S.fromList

-- | Les types de valeurs manipulées par la machine.
data FValue =
  FNone             -- ^ pas de valeur
  | FBool Bool      -- ^ booléens
  | FInt Int        -- ^ entiers machine
  | FDouble Double  -- ^ flottants
  | FChar Char      -- ^ caractères
  | FString String  -- ^ chaînes
  | FNext FInstr    -- ^ prochaine instruction (valeur spéciale pour fnext)
  deriving (Eq)

instance Show FValue where
  show FNone = "."
  show (FBool b) = show b
  show (FInt n) = show n
  show (FDouble x) = show x
  show (FChar c) = show c
  show (FString s) = show s
  show (FNext instr) = "<" <> show instr <> ">"

-- | Les instructions élémentaires.
data FInstr =
  FVal FValue            -- ^ une valeur comme instruction
  | FPrim FPrimitive     -- ^ une primitive
  | FWord String         -- ^ un mot
  | FDef String FProgram -- ^ une définition de mot
  deriving (Show, Eq)

-- | Les primitives supportées par l'interprète.
data FPrimitive =
  POP
  | EMIT
  | DUP
  | ADD
  | MUL
  | SUB
  | DIV
  | FEQ
  | FLT
  | FLE
  | FGT
  | FGE
  | IFP
  | ELSEP
  | THENP
  deriving (Show, Eq)

-- | Les erreurs runtime de la machine.
data FError =
  FErrStackEmpty
  | FErrNotImplemented String
  | FErrNoSuchWord String
  | FErrEmptyProgram
  | FErrTypeError String
  | FErrDivisionByZero
  | FErrMalformedConditional String
  | FErrUnexpectedMarker String
  deriving (Eq)

instance Show FError where
  show FErrStackEmpty = "Empty Stack"
  show (FErrNotImplemented s) = "Not implemented: " <> s
  show (FErrNoSuchWord w) = "No such word: " <> w
  show FErrEmptyProgram = "End of prorgram"
  show (FErrTypeError s) = "Type error: " <> s
  show FErrDivisionByZero = "Division by zero"
  show (FErrMalformedConditional s) = "Malformed conditional: " <> s
  show (FErrUnexpectedMarker s) = "Unexpected marker: " <> s

type FProgram = [FInstr]

-- | L'état complet de la machine Forth.
data FMachine =
  FMachine { fStack :: [FValue]
           , fWords :: Map String (Seq FProgram)
           , fProg :: FProgram
           }
  deriving (Eq)

instance Show FMachine where
  show (FMachine { fStack = stk, fProg = p }) =
    "<stack=" <> show stk <> ", prog=" <> show p <> ">"

-- | Table initiale des mots prédéfinis.
initialFMachine :: FMachine
initialFMachine = FMachine {
  fStack = []
  , fWords = M.fromList
      [ ("POP", mkSeq [[FPrim POP]])
      , ("EMIT", mkSeq [[FPrim EMIT]])
      , ("DUP", mkSeq [[FPrim DUP]])
      , ("+", mkSeq [[FPrim ADD]])
      , ("*", mkSeq [[FPrim MUL]])
      , ("-", mkSeq [[FPrim SUB]])
      , ("/", mkSeq [[FPrim DIV]])
      , ("=", mkSeq [[FPrim FEQ]])
      , ("<", mkSeq [[FPrim FLT]])
      , ("<=", mkSeq [[FPrim FLE]])
      , (">", mkSeq [[FPrim FGT]])
      , (">=", mkSeq [[FPrim FGE]])
      , ("TRUE", mkSeq [[FVal (FBool True)]])
      , ("FALSE", mkSeq [[FVal (FBool False)]])
      , ("IF", mkSeq [[FPrim IFP]])
      , ("ELSE", mkSeq [[FPrim ELSEP]])
      , ("THEN", mkSeq [[FPrim THENP]])
      ]
  , fProg = []
  }

endOfProgram :: FMachine -> Bool
endOfProgram (FMachine { fProg = [] }) = True
endOfProgram _ = False

type ForthResult = Either FError FValue

fnext :: FMachine -> (ForthResult, FMachine)
fnext fm@(FMachine { fProg = [] }) = (Left FErrEmptyProgram, fm)
fnext fm@(FMachine { fProg = (x:xs) }) = (Right $ FNext x, fm { fProg = xs })

-- | Dépiler.
fpop :: FMachine -> (ForthResult, FMachine)
fpop fm@(FMachine { fStack = [] }) = (Left FErrStackEmpty, fm)
fpop fm@(FMachine { fStack = (x:xs) }) = (Right x, fm { fStack = xs })

-- | Empiler.
fpush :: FValue -> FMachine -> (ForthResult, FMachine)
fpush x fm@(FMachine { fStack = xs }) = (Right FNone, fm { fStack = (x:xs) })

-- | Dupliquer le sommet de pile.
fdup :: FMachine -> (ForthResult, FMachine)
fdup fm@(FMachine { fStack = [] }) = (Left FErrStackEmpty, fm)
fdup fm@(FMachine { fStack = (x:xs) }) = (Right FNone, fm { fStack = x:x:xs })

-- | Chercher et utiliser la (dernière) définition d'un mot.
fword :: String -> FMachine -> (ForthResult, FMachine)
fword word fm@(FMachine { fWords = fws, fProg = prog }) =
  case M.lookup word fws of
    Nothing -> (Left $ FErrNoSuchWord word, fm)
    Just Empty -> error "Empty word sequence"
    Just (p :<| _) -> (Right FNone, fm { fProg = p <> prog})

-- | Charger un (nouveau) programme dans la FMachine.
fload :: FProgram -> FMachine -> (ForthResult, FMachine)
fload prog fm = (Right FNone, fm { fProg = prog })

-- | Remplacer le programme courant par un autre.
fsetProg :: FProgram -> FMachine -> (ForthResult, FMachine)
fsetProg prog fm = (Right FNone, fm { fProg = prog })

-- | Enregistrer une (nouvelle) définition pour un mot.
fdef :: String -> FProgram -> FMachine -> (ForthResult, FMachine)
fdef word prog fm@(FMachine { fWords = fws }) =
  (Right FNone, fm { fWords = case M.lookup word fws of
                                Nothing -> M.insert word (S.singleton prog) fws
                                Just progs -> M.insert word (prog :<| progs) fws })

-- | Dépile deux valeurs. L'ordre logique des opérandes est :
--   premier opérande puis second opérande.
fpop2 :: FMachine -> (Either FError (FValue, FValue), FMachine)
fpop2 fm =
  case fpop fm of
    (Left err, fm1) -> (Left err, fm1)
    (Right x2, fm1) ->
      case fpop fm1 of
        (Left err, fm2) -> (Left err, fm2)
        (Right x1, fm2) -> (Right (x1, x2), fm2)

isNumeric :: FValue -> Bool
isNumeric (FInt _) = True
isNumeric (FDouble _) = True
isNumeric _ = False

toDouble :: FValue -> Maybe Double
toDouble (FInt n) = Just (fromIntegral n)
toDouble (FDouble x) = Just x
toDouble _ = Nothing

numBin :: String -> (Int -> Int -> Int) -> (Double -> Double -> Double) -> FValue -> FValue -> Either FError FValue
numBin _ opI _ (FInt a) (FInt b) = Right $ FInt (opI a b)
numBin name _ opD a b =
  case (toDouble a, toDouble b) of
    (Just x, Just y) -> Right $ FDouble (opD x y)
    _ -> Left $ FErrTypeError (name <> " expects two numeric operands")

cmpNum :: String -> (Double -> Double -> Bool) -> FValue -> FValue -> Either FError FValue
cmpNum name op a b =
  case (toDouble a, toDouble b) of
    (Just x, Just y) -> Right $ FBool (op x y)
    _ -> Left $ FErrTypeError (name <> " expects two numeric operands")

valEq :: FValue -> FValue -> Bool
valEq (FInt a) (FDouble b) = fromIntegral a == b
valEq (FDouble a) (FInt b) = a == fromIntegral b
valEq a b = a == b

pushResult :: Either FError FValue -> FMachine -> (ForthResult, FMachine)
pushResult (Left err) fm = (Left err, fm)
pushResult (Right v) fm = fpush v fm

applyBinary :: (FValue -> FValue -> Either FError FValue) -> FMachine -> (ForthResult, FMachine)
applyBinary op fm =
  case fpop2 fm of
    (Left err, fm1) -> (Left err, fm1)
    (Right (x1, x2), fm1) -> pushResult (op x1 x2) fm1

fadd :: FMachine -> (ForthResult, FMachine)
fadd = applyBinary (numBin "+" (+) (+))

fmul :: FMachine -> (ForthResult, FMachine)
fmul = applyBinary (numBin "*" (*) (*))

fsub :: FMachine -> (ForthResult, FMachine)
fsub = applyBinary (numBin "-" (-) (-))

divValues :: FValue -> FValue -> Either FError FValue
divValues _ (FInt 0) = Left FErrDivisionByZero
divValues _ (FDouble 0.0) = Left FErrDivisionByZero
divValues (FInt a) (FInt b) = Right $ FInt (a `div` b)
divValues a b =
  case (toDouble a, toDouble b) of
    (_, Just 0.0) -> Left FErrDivisionByZero
    (Just x, Just y) -> Right $ FDouble (x / y)
    _ -> Left $ FErrTypeError "/ expects two numeric operands"

fdivv :: FMachine -> (ForthResult, FMachine)
fdivv = applyBinary divValues

feqv :: FMachine -> (ForthResult, FMachine)
feqv = applyBinary (\x y -> Right $ FBool (valEq x y))

flt :: FMachine -> (ForthResult, FMachine)
flt = applyBinary (cmpNum "<" (<))

fle :: FMachine -> (ForthResult, FMachine)
fle = applyBinary (cmpNum "<=" (<=))

fgt :: FMachine -> (ForthResult, FMachine)
fgt = applyBinary (cmpNum ">" (>))

fge :: FMachine -> (ForthResult, FMachine)
fge = applyBinary (cmpNum ">=" (>=))
