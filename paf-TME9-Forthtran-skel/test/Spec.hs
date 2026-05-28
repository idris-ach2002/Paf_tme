module Main where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Text.Megaparsec (runParser, errorBundlePretty)
import Control.Monad.Trans.Except (runExceptT)
import Control.Monad.Trans.State.Strict (runStateT)

import FInterp
import FParser
import FState

parsePhraseOrFail :: String -> FProgram
parsePhraseOrFail s =
  case runParser fphrase "<test>" s of
    Left err -> error (errorBundlePretty err)
    Right prog -> prog

execLines :: [String] -> IO (Either FError FValue, FMachine)
execLines = go initialFMachine
  where
    go fm [] = pure (Right FNone, fm)
    go fm (line:rest) = do
      let prog = parsePhraseOrFail line
      (res, fm') <- runStateT (runExceptT (execProg False prog)) fm
      case res of
        Left err -> pure (Left err, fm')
        Right _ -> go fm' rest

prop_fdupDuplicatesTop :: Int -> [Int] -> Property
prop_fdupDuplicatesTop x xs =
  let fm = initialFMachine { fStack = map FInt (x:xs) }
      (res, fm') = fdup fm
  in res === Right FNone .&&. fStack fm' === map FInt (x:x:xs)

prop_addCommutes :: Int -> Int -> Property
prop_addCommutes a b =
  let fm1 = initialFMachine { fStack = [FInt b, FInt a] }
      fm2 = initialFMachine { fStack = [FInt a, FInt b] }
      (_, fm1') = fadd fm1
      (_, fm2') = fadd fm2
  in fStack fm1' === fStack fm2'

main :: IO ()
main = hspec $ do
  describe "Primitives de pile" $ do
    it "DUP duplique le sommet de pile" $ do
      (_, fm) <- execLines ["42 DUP ;"]
      fStack fm `shouldBe` [FInt 42, FInt 42]

    prop "fdup duplique toujours la tête de pile" prop_fdupDuplicatesTop

  describe "Opérations arithmétiques" $ do
    it "+ additionne les deux sommets" $ do
      (_, fm) <- execLines ["2 3 + ;"]
      fStack fm `shouldBe` [FInt 5]

    it "- respecte l'ordre des opérandes" $ do
      (_, fm) <- execLines ["42 3 - ;"]
      fStack fm `shouldBe` [FInt 39]

    it "* multiplie les deux sommets" $ do
      (_, fm) <- execLines ["6 7 * ;"]
      fStack fm `shouldBe` [FInt 42]

    it "/ effectue la division entière sur deux Int" $ do
      (_, fm) <- execLines ["8 2 / ;"]
      fStack fm `shouldBe` [FInt 4]

    it "/ signale une division par zéro" $ do
      (res, _) <- execLines ["8 0 / ;"]
      res `shouldBe` Left FErrDivisionByZero

    prop "l'addition entière est commutative" prop_addCommutes

  describe "Comparaisons et booléens" $ do
    it "= compare correctement deux entiers" $ do
      (_, fm) <- execLines ["5 5 = ;"]
      fStack fm `shouldBe` [FBool True]

    it "<, <=, > et >= produisent des booléens" $ do
      (_, fm1) <- execLines ["3 5 < ;"]
      (_, fm2) <- execLines ["5 5 <= ;"]
      (_, fm3) <- execLines ["5 4 > ;"]
      (_, fm4) <- execLines ["5 5 >= ;"]
      fStack fm1 `shouldBe` [FBool True]
      fStack fm2 `shouldBe` [FBool True]
      fStack fm3 `shouldBe` [FBool True]
      fStack fm4 `shouldBe` [FBool True]

    it "TRUE et FALSE poussent des booléens" $ do
      (_, fm) <- execLines ["TRUE FALSE ;"]
      fStack fm `shouldBe` [FBool False, FBool True]

  describe "Mots définis en Forth" $ do
    it "SQUARE peut être défini en Forth avec DUP et *" $ do
      (_, fm) <- execLines [": SQUARE DUP * ;", "8 SQUARE ;"]
      fStack fm `shouldBe` [FInt 64]

  describe "Alternatives IF / ELSE / THEN" $ do
    it "IF THEN exécute le conséquent quand la condition vaut TRUE" $ do
      (_, fm) <- execLines ["TRUE IF 1 THEN ;"]
      fStack fm `shouldBe` [FInt 1]

    it "IF THEN saute le conséquent quand la condition vaut FALSE" $ do
      (_, fm) <- execLines ["FALSE IF 1 THEN ;"]
      fStack fm `shouldBe` []

    it "IF ELSE THEN choisit l'alternant quand la condition vaut FALSE" $ do
      (_, fm) <- execLines ["FALSE IF 1 ELSE 2 THEN ;"]
      fStack fm `shouldBe` [FInt 2]

    it "gère correctement les conditionnelles imbriquées" $ do
      (_, fm) <- execLines ["TRUE IF FALSE IF 1 ELSE 2 THEN ELSE 3 THEN ;"]
      fStack fm `shouldBe` [FInt 2]

    it "signale une erreur si ELSE est exécuté hors d'un IF" $ do
      (res, _) <- execLines ["ELSE ;"]
      res `shouldBe` Left (FErrUnexpectedMarker "ELSE")

  describe "Factorielle en Forth" $ do
    it "permet de coder FACT en Forth" $ do
      (_, fm) <- execLines
        [ ": FACT DUP 1 <= IF POP 1 ELSE DUP 1 - FACT * THEN ;"
        , "5 FACT ;"
        ]
      fStack fm `shouldBe` [FInt 120]
