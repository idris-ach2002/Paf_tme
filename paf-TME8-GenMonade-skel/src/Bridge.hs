module Bridge where

data IslandBridge =
  BridgeOpened Int Int Int Int 
  | BridgeClosed Int Int Int
  deriving (Eq, Show)

-- smart constructor
mkBridge :: Int -> Int -> Int -> Int -> IslandBridge
mkBridge lim nbTo nbI nbFrom
  | nbTo + nbI + nbFrom < lim = BridgeOpened lim nbTo nbI nbFrom
  | nbTo + nbI + nbFrom == lim = BridgeClosed lim nbTo nbFrom
  | otherwise = error "Wrong bridge (limit exceeded)"

-- accessors
nbCarsOnIsland :: IslandBridge -> Int
nbCarsOnIsland (BridgeOpened _ _ nbI _) = nbI
nbCarsOnIsland (BridgeClosed lim nbTo nbFrom) = lim - (nbFrom + nbTo)

nbCarsToIsland :: IslandBridge -> Int
nbCarsToIsland (BridgeOpened _ nbTo _ _) = nbTo
nbCarsToIsland (BridgeClosed _ nbTo _) = nbTo

nbCarsFromIsland :: IslandBridge -> Int
nbCarsFromIsland (BridgeOpened _ _ _ nbFrom) = nbFrom
nbCarsFromIsland (BridgeClosed _ _ nbFrom) = nbFrom

nbCars :: IslandBridge -> Int
nbCars (BridgeOpened _ nbTo nbI nbFrom) = nbTo + nbI + nbFrom
nbCars (BridgeClosed lim _ _) = lim

bridgeLimit :: IslandBridge -> Int
bridgeLimit (BridgeOpened lim _ _ _) = lim
bridgeLimit (BridgeClosed lim _ _) = lim

-- invariant
islandBridge_inv :: IslandBridge -> Bool
islandBridge_inv b@(BridgeOpened lim _ _ _) =
  0 <= nbCars b && nbCars b <= lim
islandBridge_inv b@(BridgeClosed lim _ _) =
  nbCars b == lim

-- initialisation
initBridge :: Int -> IslandBridge
initBridge lim = mkBridge lim 0 0 0

initBridge_pre :: Int -> Bool
initBridge_pre lim = lim > 0

-- opération : entrée du continent vers l'île
enterToIsland :: IslandBridge -> IslandBridge
enterToIsland (BridgeOpened lim nbTo nbI nbFrom) = mkBridge lim (nbTo+1) nbI nbFrom
enterToIsland (BridgeClosed _ _ _) = error "Cannot enter bridge to island"

enterToIsland_pre :: IslandBridge -> Bool
enterToIsland_pre b@(BridgeOpened lim _ _ _) = nbCars b < lim
enterToIsland_pre (BridgeClosed _ _ _) = False

-- opération : sortie du pont côté île
-- une voiture quitte le pont vers l'île :
--   * nbTo diminue
--   * nbCarsOnIsland augmente
-- le nombre total de voitures reste inchangé
leaveToIsland :: IslandBridge -> IslandBridge
leaveToIsland bridge =
  mkBridge (bridgeLimit bridge)
           (nbCarsToIsland bridge - 1)
           (nbCarsOnIsland bridge + 1)
           (nbCarsFromIsland bridge)

leaveToIsland_pre :: IslandBridge -> Bool
leaveToIsland_pre bridge = nbCarsToIsland bridge > 0

-- opération : entrée sur le pont depuis l'île
-- une voiture quitte l'île et se place sur le pont vers le continent
enterFromIsland :: IslandBridge -> IslandBridge
enterFromIsland bridge =
  mkBridge (bridgeLimit bridge)
           (nbCarsToIsland bridge)
           (nbCarsOnIsland bridge - 1)
           (nbCarsFromIsland bridge + 1)

enterFromIsland_pre :: IslandBridge -> Bool
enterFromIsland_pre bridge = nbCarsOnIsland bridge > 0

-- opération : sortie du pont côté continent
-- une voiture quitte le système : le nombre total diminue
leaveFromIsland :: IslandBridge -> IslandBridge
leaveFromIsland bridge =
  mkBridge (bridgeLimit bridge)
           (nbCarsToIsland bridge)
           (nbCarsOnIsland bridge)
           (nbCarsFromIsland bridge - 1)

leaveFromIsland_pre :: IslandBridge -> Bool
leaveFromIsland_pre bridge = nbCarsFromIsland bridge > 0

