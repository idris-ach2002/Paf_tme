module Main where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import Bridge
import PAF_TME8_GenMonad

sizeBinTree :: BinTree a -> Int
sizeBinTree Tip = 0
sizeBinTree (Node _ l r) = 1 + sizeBinTree l + sizeBinTree r

natToInt :: Nat -> Int
natToInt Z = 0
natToInt (S n) = 1 + natToInt n

main :: IO ()
main = hspec $ do
  describe "Générateurs élémentaires" $ do
    prop "chooseNat génère toujours une valeur entre 1 et n" $ \(Positive n) ->
      forAll (chooseNat n) $ \x -> x >= (1 :: Int) && x <= n

    prop "chooseInv2 renvoie toujours l'opposé d'une valeur positive générée" $ \(Positive n) ->
      forAll (chooseInv2 (chooseNat n :: Gen Int)) $ \x -> x <= (-1) && x >= (-n)

    prop "genPair2 produit bien un couple de valeurs dans les bornes annoncées" $ \(Positive n) ->
      forAll (genPair2 (chooseNat n :: Gen Int) arbitrary) $ \(x, b) ->
        x >= 1 && x <= n && (b == True || b == False)

  describe "Générateurs structurés" $ do
    prop "genPersonne respecte les contraintes du sujet" $
      forAll genPersonne $ \p ->
        length (nom p) == 10
        && length (prenom p) == 10
        && age p >= 7 && age p <= 99

    prop "genGeom respecte les contraintes des constructeurs" $
      forAll genGeom $ \g -> case g of
        Point -> True
        Rect l w -> l >= 5 && l <= 60 && w >= 1 && w <= 40 && l >= w
        Circle r -> r >= 1 && r <= 10

    prop "listOfSize génère exactement la taille demandée" $ \(NonNegative n) ->
      forAll (listOfSize (chooseNat (10 :: Int)) n) $ \xs -> length xs == n

    prop "genNat respecte la borne donnée par le paramètre de taille" $ \(NonNegative n) ->
      forAll (resize n genNat) $ \nat -> natToInt nat >= 0 && natToInt nat <= n

    prop "genBinTree respecte le paramètre de taille" $ \(NonNegative n) ->
      forAll (resize n (genBinTree (arbitrary :: Gen Int))) $ \tree -> sizeBinTree tree == n

  describe "Pont et générateurs avec invariant" $ do
    prop "genBridgeOk satisfait toujours l'invariant" $
      forAll genBridgeOk islandBridge_inv

    prop "genBridge satisfait toujours l'invariant" $
      forAll genBridge islandBridge_inv

    prop "enterToIsland préserve l'invariant quand la précondition est vraie" $
      forAll genBridgeOk $ \b ->
        enterToIsland_pre b ==> islandBridge_inv (enterToIsland b)

    prop "leaveToIsland préserve l'invariant quand la précondition est vraie" $
      forAll genBridgeOk $ \b ->
        leaveToIsland_pre b ==> islandBridge_inv (leaveToIsland b)

    prop "enterFromIsland préserve l'invariant quand la précondition est vraie" $
      forAll genBridgeOk $ \b ->
        enterFromIsland_pre b ==> islandBridge_inv (enterFromIsland b)

    prop "leaveFromIsland préserve l'invariant quand la précondition est vraie" $
      forAll genBridgeOk $ \b ->
        leaveFromIsland_pre b ==> islandBridge_inv (leaveFromIsland b)

    it "interpBridge rejette une liste sans initialisation" $
      interpBridge [Act_EnterToIsland] `shouldBe`
        Left "List of actions must be non-empty and start with an initialization"
