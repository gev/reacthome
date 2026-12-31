module Main (main) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.Aeson (Value, eitherDecode, withObject, (.:))
import Data.Aeson.Types (parseEither)
import Data.Binary.Get (getLazyByteString, getWord32le, isEmpty, runGetOrFail)
import Data.ByteString.Lazy qualified as BL
import Data.List (nub)
import Data.Text qualified as T
import Vision.Glb (renderGlb)
import Vision.Glue (loadCatalog, loadScene)
import Vision.Scene
import Vision.Svg (renderSvg)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

main :: IO ()
main = do
    models <- loadCatalog "equipment"
    let checkModel name moduleName entry verify = do
            single <- loadScene "equipment" moduleName entry
            case [parts | (label, parts) <- models, label == name] of
                [parts] -> do
                    check (T.unpack name ++ " matches individual export") (parts == single)
                    verify parts
                _ -> fail ("Expected exactly one catalog entry for " ++ T.unpack name)
    let housings = [sec | (name, Part sec _ _ : _) <- models, name /= "LKG"]
        graphite sec = all (\e -> e.finish.color == "#444343" && e.finish.faceMaterial == Plastic)
                           sec.profile && case sec of
            Revolution{} -> True
            Plate{} -> sec.endColor == "#444343"
            _ -> sec.endColor == "#444343" && sec.endMaterial == Plastic
    check "Graphite enclosures use the same plastic on faces and bevels" $
        length housings == length models - 1 && all graphite housings
    checkModel "DIM12" "dins.dim12" "dim12" checkDim12
    checkModel "Relay12" "dins.relay12" "relay12" checkRelay12
    checkModel "Hub4" "dins.hub4" "hub4" checkHub4
    checkModel "LED12" "dins.led12" "led12" checkLed12
    checkModel "MIX12_6" "dins.mix12_6" "mix12_6" checkMix12_6
    checkModel "SRV" "dins.srv" "srv" checkSrv
    checkModel "Doppler 1" "sensors.doppler" "doppler1" (checkDoppler 35.4 38.4)
    checkModel "Doppler 5" "sensors.doppler" "doppler5" (checkDoppler 57 25.3493)
    check "Doppler base and connector artwork" $
        fmap (take 8) (lookup "Doppler 1" models) == fmap (take 8) (lookup "Doppler 5" models)
    checkModel "LKG" "sensors.lkg" "lkg" checkLkg
    checkModel "SoundBox" "multimedia.soundbox" "soundbox" checkSoundBox
    checkModel "TouchPanel" "panels.touch10" "touch10" checkTouchPanel
    checkModel "MIX-H" "heating.mix-h" "mix-h" checkMixH
    checkGlass models
    checkModel "Smart 2AT" "switches.smart" "smart-2at" (checkAT "2at" 2 1 21 10892)
    checkModel "Smart 4AT" "switches.smart" "smart-4at" (checkAT "4at" 4 1 28 11816)
    checkModel "Smart 4ATD" "switches.smart" "smart-4atd" (checkAT "4atd" 4 2 34 12520)
    checkModel "Smart 6AT" "switches.smart" "smart-6at" (checkAT "6at" 6 2 34 12704)
    checkModel "Ethernet" "sockets.ethernet" "ethernet" (checkOutlet "Ethernet" 34 4 5 1616)
    checkModel "C13" "sockets.c13" "c13" (checkOutlet "C13" 41 4 7 2480)
    checkModel "Schuko" "sockets.schuko" "schuko" (checkOutlet "Schuko" 57 1 7 2284)
    checkModel "USB" "sockets.usb" "usb" (checkOutlet "USB" 57 3 10 3188)
    checkRevolution
    checkPlate

checkDim12 :: Scene -> IO ()
checkDim12 parts = do
    check "DIM12 bounds" $ bounds parts == Just ((-55,-45.99,0),(55,45.99,68.3))
    check "DIM12 terminals" $
        map (width . section) parts == [110] ++ replicate 11 10 ++ [15,20]
    check "DIM12 orientation" $ map reversed parts == replicate 7 False ++ replicate 7 True
    check "DIM12 positions" $ map origin (drop 12 parts) ==
        [(16.2,-34.5,7.45), (41.18261,-34.5,7.44296)]
    let faces = [f | part <- parts, Edge _ f <- part.section.profile]
    check "DIM12 print contours" $
        [length rings | (_, Contours rings) <- concatMap marking faces] == [23,6,29,11]
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "DIM12 29 contacts" $ T.count "<circle " svg == 58
    check "DIM12 indicator and ink" $
        "#FEC2A8" `T.isInfixOf` svg && "#A9A6A5" `T.isInfixOf` svg
    checkGlb 4 12200 parts

checkRelay12 :: Scene -> IO ()
checkRelay12 parts = do
    check "STL bounds" $ bounds parts == Just ((-55,-45.99,0),(55,45.99,68.3))
    check "widths" $ map (width . section) parts == [110] ++ replicate 12 10 ++ [20]
    check "rows" $ map reversed parts == replicate 7 False ++ replicate 7 True
    check "RSS location" $ any ((== (41.22,-34.5,7.45)) . origin) parts
    let faces = [f | part <- parts, Edge _ f <- part.section.profile]
        marks = concatMap marking faces
        wells = [w | p <- drop 1 parts, [_, w] <- [(p.section.profile !! 2).finish.relief]]
        inlets = [port | p <- drop 1 parts, [mouth, _] <- [(p.section.profile !! 1).finish.relief],
                         [port] <- [mouth.children]]
        slotted well = well.outline == Circle (2.5, 5.3) 2 && well.depth == 2.9 &&
            case well.children of
                [base] -> base.depth == 2.2 && base.material == Metal &&
                    map (\land -> (land.depth, land.material)) base.children == replicate 2 (1.5, Metal)
                _ -> False
    check "Slotted metal screws inside each well" $ length wells == 13 && all slotted wells
    check "Copper at the bottom of each insulated wire port" $
        map (\d -> (d.depth, d.material, d.wallMaterial)) inlets == replicate 13 (6.9, Copper, Matte)
    check "retain all rings in each marking" $
        [length rings | (_, Contours rings) <- marks] == [20,9,25,11]
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "two circles per visible contact" $ T.count "<circle " svg == 56
    check "even-odd compound outlines" $
        T.count "fill-rule=\"evenodd\"" svg == length marks
    check "front projection" $ "viewBox=\"0 0 110 91.98\"" `T.isInfixOf` svg
    check "Relay12 lettering" $ "#A9A6A6" `T.isInfixOf` svg
    check "indicator" $ "#FEA8FE" `T.isInfixOf` svg
    check "terminal pins" $ T.count "#ADADAD" svg == 56
    check "degenerate section" $ case triangulate [(0,0),(0,0),(1,1)] of
        Left _ -> True
        _ -> False
    checkGlb 4 11788 parts

checkEthernet :: Edge -> IO ()
checkEthernet edge = check "Recessed RJ45 with eight contacts" $ case edge.finish.relief of
    rim : _ -> case rim.children of
        jack : _ -> jack.depth == 9 &&
            map (\pin -> (pin.depth, pin.material)) jack.children == replicate 8 (5.6, Copper)
        _ -> False
    _ -> False

checkHub4 :: Scene -> IO ()
checkHub4 parts = do
    let housing ps = [e | part <- take 1 ps, e <- part.section.profile]
        outlines = [length rings | Edge _ f <- housing parts, (_, Contours rings) <- f.marking]
    check "Hub4 bounds" $ bounds parts == Just ((-55,-45.99,0),(55,45.99,68.3))
    check "Hub4 terminals" $
        map (width . section) parts == [110,15,15,15,15,10,15,30,30,20]
    check "Hub4 orientation" $
        map reversed parts == [False] ++ replicate 5 True ++ replicate 4 False
    check "Hub4 lower row" $ map origin (take 5 (drop 1 parts)) ==
        [(x,-34.5,7.44296) | x <- [-43.83739,-26.83739,-8.83739,9.16261]]
        ++ [(46.22,-34.5,7.45)]
    check "Hub4 upper row" $ map origin (drop 6 parts) ==
        [(-43.76261,34.5,7.44296),(-19.3,34.5,7.45),
         (12.61,34.5,7.45),(39.7,34.5,7.45)]
    check "Hub4 legends" $ outlines == [40,7,36]
    checkEthernet (last (housing parts))
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "Hub4 contacts" $ T.count "#ADADAD" svg == 66
    check "Hub4 indicator and ink" $
        "#FEFEA7" `T.isInfixOf` svg && "#A9A6A5" `T.isInfixOf` svg
    check "side port hidden from front" $ not ("#C77D52" `T.isInfixOf` svg)
    checkGlb 5 14040 parts

checkLed12 :: Scene -> IO ()
checkLed12 parts = do
    let row x y z = [(x + dx, y, z) | dx <- [0,12,24,38,50,62]]
        positions = row (-46.26261) 34.5 7.44296 ++ row (-46.3) (-34.5) 7.45
        faces = [f | part <- parts, Edge _ f <- part.section.profile]
    check "LED12 bounds" $ bounds parts == Just ((-55,-45.99,0),(55,45.99,68.3))
    check "LED12 terminals" $ map (width . section) parts == [110] ++ replicate 12 10 ++ [20]
    check "LED12 PWM groups and RSS" $
        map origin (drop 1 parts) == positions ++ [(41.22,-34.5,7.45)]
    check "LED12 orientation" $ map reversed parts == replicate 7 False ++ replicate 7 True
    check "LED12 legends" $
        [length rings | (_, Contours rings) <- concatMap marking faces] == [20,6,25,11]
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "LED12 contacts" $ T.count "#ADADAD" svg == 56
    check "LED12 indicator and ink" $
        "#688DF2" `T.isInfixOf` svg && "#A8A6A6" `T.isInfixOf` svg
    checkGlb 3 11788 parts

checkMix12_6 :: Scene -> IO ()
checkMix12_6 parts = do
    let faces = [f | part <- parts, Edge _ f <- part.section.profile]
    check "MIX12_6 bounds" $ bounds parts == Just ((-55,-45.99,0),(55,45.99,68.3))
    check "MIX12_6 terminals" $
        map (width . section) parts == [110,30,30,30] ++ replicate 6 10 ++ [20]
    check "MIX12_6 digital inputs" $
        map origin (take 3 (drop 1 parts)) == [(x,34.5,7.35) | x <- [-36.3,-4.3,27.7]]
    check "MIX12_6 relay outputs and RSS" $
        map origin (drop 4 parts) ==
            [(-46.3 + dx,-34.5,7.45) | dx <- [0,12,24,36,48,60]] ++ [(41.22,-34.5,7.45)]
    check "MIX12_6 orientation" $ map reversed parts == replicate 4 False ++ replicate 7 True
    check "MIX12_6 legends" $
        [length rings | (_, Contours rings) <- concatMap marking faces] == [32,8,20,11]
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "MIX12_6 contacts" $ T.count "#ADADAD" svg == 68
    check "MIX12_6 indicator and ink" $
        "#90FEFE" `T.isInfixOf` svg && "#B2B0AE" `T.isInfixOf` svg
    checkGlb 4 14212 parts

checkSrv :: Scene -> IO ()
checkSrv parts = do
    let housing ps = [e | part <- take 1 ps, e <- part.section.profile]
    check "SRV bounds" $ bounds parts == Just ((-55,-45.99,0),(55,45.99,68.3))
    check "SRV terminal blocks" $
        map (width . section) parts == [110,15,15,15,15,10,15,30,30,20]
    check "SRV RSM and power terminals face down" $
        map reversed parts == [False] ++ replicate 5 True ++ replicate 4 False
    check "SRV legends" $
        [length rings | Edge _ f <- housing parts, (_, Contours rings) <- f.marking] == [40,4,36]
    checkEthernet (last (housing parts))
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "SRV front view" $ T.count "#ADADAD" svg == 66 && not ("#C77D52" `T.isInfixOf` svg)
    check "SRV indicator and ink" $
        "#A8FEA8" `T.isInfixOf` svg && "#A8A6A5" `T.isInfixOf` svg
    checkGlb 5 14040 parts

checkDoppler :: Double -> Double -> Scene -> IO ()
checkDoppler height rim parts = do
    check "Doppler bounds" $ bounds parts == Just ((-39.4,-39.4,0),(39.4,39.4,height))
    check "Doppler head" $ case reverse parts of
        Part Revolution{profile = rings} _ _ : _ ->
            take 2 (reverse (map point rings)) == [(0,height),(rim,height)] &&
            all (\e -> e.finish.color == "#FFFFFF" && e.finish.faceMaterial == Plastic) rings
        _ -> False
    check "Doppler 2P, 4P and 6P plugs" $
        map (width . section) (take 3 (drop 5 parts)) == [8.41,16.03,23.65]
    let plugs = take 3 (drop 5 parts)
    check "Doppler wire ports and recessed screw heads" $
        [inlet.depth | p <- plugs, Edge _ f <- take 1 p.section.profile,
                       mouth <- f.relief, inlet <- mouth.children, inlet.material == Copper] == replicate 12 2.1 &&
        [screw.depth | p <- plugs, well <- (p.section.profile !! 7).finish.relief,
                       screw <- well.children, screw.material == Metal] == replicate 12 0.6
    let legends ps = [length rs | p <- ps, Edge _ f <- p.section.profile, (_, Contours rs) <- f.marking]
    check "Doppler rear labels" $ legends parts == [28]
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "Doppler front disc" $ "r=\"39.4\"" `T.isInfixOf` svg
    check "Doppler 5 offset dot" $ ("#B3B0AE" `T.isInfixOf` svg) == (height == 57)
    checkGlb 7 5352 parts

checkLkg :: Scene -> IO ()
checkLkg parts = do
    let bore x r ring = length ring == 24 &&
            all (\(u,v) -> abs ((u-x)^(2::Int) + v*v - r*r) < 1e-8) ring
    check "LKG rear wall has a cable outlet and a smaller offset bore" $ case parts of
        Part Plate{footprint = [_,center,side], profile = edges} (0,0,0) _ : _ ->
            bore 0 2 center && bore (-5) 1.5 side && maximum (map (snd . point) edges) == 1
        _ -> False
    let shell = [f | (i,p) <- zip [0::Int ..] parts, i /= 3, Edge _ f <- p.section.profile]
    check "LKG silver shell and indicator" $
        [f.color | f <- shell, f.faceMaterial /= AnodizedAluminum] == ["#FE9292"] &&
        all (\f -> f.color == "#C3C7C9" || f.color == "#FE9292") shell
    check "LKG bounds" $ bounds parts == Just ((-19,-19,0),(19,19,12.5))
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "LKG red ring" $
        "r=\"10.5\" fill=\"#FE9292\"" `T.isInfixOf` svg && "r=\"7.5\"" `T.isInfixOf` svg
    checkGlb 6 3756 parts

checkRevolution :: IO ()
checkRevolution = do
    let edge p = Edge p (Finish "#123456" [] [] Nothing Nothing Matte [])
        rejected ps = case revolve (map edge ps) of
            Left _ -> True
            Right _ -> False
    check "reject invalid meridians" $ all rejected
        [ [(1,0),(2,0),(2,1)], [(0,0),(-2,0),(2,1)], [(0,0),(2,0),(2,0),(2,1)]
        , [(0,0),(2,0),(1,0),(1,1)], [(0,0),(2,0),(2,2),(2,1)] ]

checkSoundBox :: Scene -> IO ()
checkSoundBox [] = fail "Missing enclosure"
checkSoundBox parts@(Part shell _ _ : _) = do
    let windows ps = [holes | Part Box{openings = holes} _ _ <- ps]
        components ps = concat [inner | Part Box{inside = inner} _ _ <- ps]
        boards = [p | p <- components parts, width p.section > 10]
        chips = [p | p <- components parts, width p.section == 9]
    check "Two populated boards share a chip profile" $
        map (width . section) boards == [86,118] && length chips == 4 &&
        length (nub (map section chips)) == 1
    check "The routing is visible on both sides" $
        all (\p -> all (not . null . drawing . finish . (p.section.profile !!)) [0,2]) boards
    check "SoundBox enclosure" $
        bounds (take 1 parts) == Just ((-80,-80,0),(80,80,40))
    check "SoundBox terminals" $
        bounds parts == Just ((-80,-80,0),(80,91.49,40)) &&
        map (width . section) (drop 1 parts) == replicate 4 10 &&
        map origin (drop 1 parts) == [(x,80,5) | x <- [-46,-30,-3.5,12.5]]
    check "SoundBox retains both 57-slot grilles" $
        map length (windows parts) == [114] &&
        all ((== 6) . length) (concat (windows parts))
    let panel = shell.profile !! 1
    checkEthernet panel
    check "SoundBox power inlet and two pins" $ case panel.finish.relief of
        [_, power] -> case power.children of
            [well] -> well.depth == 10 && map depth well.children == [1.7,1.7] &&
                [tip.depth | pin <- well.children, pin.material == Steel,
                             tip <- pin.children, tip.material == Steel] == [1.3,1.3]
            _ -> False
        _ -> False
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "SoundBox lid and screws" $
        "rx=\"9\"" `T.isInfixOf` svg && T.count "#ADADAD" svg == 16
    check "SoundBox print layer" $
        "#B0AEAD" `T.isInfixOf` svg
    check "Inside is clipped to the openings" $
        "clip-path=\"url(#windows-0)\"" `T.isInfixOf` svg &&
        all (`T.isInfixOf` svg) ["#3C7A51","#458259","#262A2A"]
    let invalid = extrusion 160 shell.endColor shell.profile 9 [[(0,0),(1,0),(1,1)]] shell.inside
    check "Openings outside the box are invalid" $ either (const True) (const False) invalid
    checkGlb 5 4360 parts

checkTouchPanel :: Scene -> IO ()
checkTouchPanel parts = do
    check "Touch10 assembly including the magnets" $
        bounds parts == Just ((-129,-88,0),(129,88,37.5)) &&
        [pos | Part Revolution{width = 20, profile = rings} pos _ <- parts,
               all ((== Steel) . faceMaterial . finish) rings] ==
            [(-45.5,55,0),(45.5,55,0),(-45.5,-55,0),(45.5,-55,0)]
    frame <- loadScene "equipment" "panels.touch10.frame" "frame"
    back <- loadScene "equipment" "panels.touch10.back" "back"
    let silver sec = all (\e -> e.finish.faceMaterial == AnodizedAluminum &&
                               e.finish.color == "#C3C7C9") sec.profile &&
            sec.endColor == "#C3C7C9" && case sec of
                Plate{} -> True
                _ -> sec.endMaterial == AnodizedAluminum
    check "Separate silver frame and graphite rear cover" $
        init parts == back ++ frame && all (silver . section) frame &&
        all (\f -> f.faceMaterial == Plastic && f.color == "#444343")
            [e.finish | p <- back, p.section.width >= 120, e <- p.section.profile]
    socket <- loadScene "equipment" "components.rj45" "rj45-socket"
    check "Two recessed RJ45 sockets at 16.6 mm pitch" $
        all (\y -> all (\part -> place (-59,y,7.059) False part `elem` parts) socket)
            [-49.2,-32.6] &&
        length [() | Part Section{endColor = "#C77D52", endMaterial = Copper} _ _ <- socket] == 8
    check "RJ45 ports fit the rear cover opening" $
        length [() | Part Section{endColor = "#C77D52", endMaterial = Copper} _ _ <- parts] == 16 &&
        case bounds socket of
            Just ((x0,0,0),(x1,w,h)) -> x0 > -1 && x1 <= 17 && w < 16.6 && h <= 12.4
            _ -> False
    let faces = [f | p <- parts, Edge _ f <- p.section.profile]
    check "Rear vent array" $
        length [() | f <- faces, ("#242324", Circle _ 1) <- f.drawing] == 100
    case [picture | f <- faces, Just picture <- [f.image]] of
        [FaceImage (ImageAsset uri) 15 15 15 15] -> do
            svg <- either (fail . T.unpack) pure (renderSvg parts)
            check "One embedded JPEG at the active display size" $
                "data:image/jpeg;base64,/9j/" `T.isPrefixOf` uri &&
                T.count uri svg == 1 && not ("#B8D5EF10" `T.isInfixOf` svg) &&
                "<image x=\"15\" y=\"15\" width=\"225\" height=\"143\"" `T.isInfixOf` svg
        _ -> fail "Expected one image on the glass"
    check "Only the display face is glass" $
        [f | f <- faces, f.faceMaterial == Glass] == [f | f <- faces, f.image /= Nothing]
    checkGlb 32 4980 parts

checkGlass :: [(T.Text, Scene)] -> IO ()
checkGlass models = do
    base <- loadScene "equipment" "switches.bottom" "bottom"
    check "Glass common base" $ bounds base == Just ((-47.2,-47.2,0),(47.2,47.2,29.5))
    check "Glass terminal and mounting apertures" $
        [length rings - 1 | Part Plate{footprint = rings} _ _ <- base] == [28,1,1,1,1,1,4,1,73,1]
    check "Glass rear connector cavities and metal pins" $
        [pin.depth | p <- base, Edge _ f <- take 1 p.section.profile, well <- f.relief,
                     collar <- well.children, pin <- collar.children, pin.material == Copper] ==
            replicate 15 1.6
    check "Glass rear print" $
        [length rings | p <- base, Edge _ f <- take 1 p.section.profile,
            ("#898584", Contours rings) <- f.marking] == [33]
    check "Glass catalog contains assembled switches only" $
        null [name | (name,_) <- models, any (`T.isPrefixOf` name) ["Bottom", "Top "]]
    forM_ [("2G","2g",2),("4G","4g",4),("4GD","4gd",4),("6G","6g",6)] $
        \(name, suffix, buttons) -> do
            unit <- loadScene "equipment" "switches.glass" ("top-" <> suffix)
            let label = "Smart " <> name
                combined = base ++ map (place (0,0,18.39) False) unit
            check "Glass standalone top" $ bounds unit == Just ((-50,-50,0),(50,50,15.11))
            check (T.unpack label ++ " interchangeable head") $
                [parts | (key,parts) <- models, key == label] == [combined] &&
                bounds combined == Just ((-50,-50,0),(50,50,33.5))
            svg <- either (fail . T.unpack) pure (renderSvg combined)
            check "Glass backlight and flat artwork" $
                length [() | p <- unit, Edge _ f <- p.section.profile, f.faceMaterial == Glass] == 1 &&
                T.count "#F9EFA9" svg == buttons && not ("#B8D5EF10" `T.isInfixOf` svg) &&
                not ("#898584" `T.isInfixOf` svg) &&
                ("#5278FF" `T.isInfixOf` svg) == (suffix == "4gd")
            checkGlb 15 (if suffix == "4gd" then 9956 else 9712) combined

checkOutlet :: T.Text -> Double -> Int -> Int -> Int -> Scene -> IO ()
checkOutlet name thickness apertures meshes triangles parts = do
    check "Outlet dimensions" $ bounds parts == Just ((-50,-50,0),(50,50,thickness))
    let (body,inserts) = splitAt 4 parts
        bores ps = [length loops - 1 | Part Plate{footprint = loops} _ _ <- ps]
    check "Rear shell, mounting plate and perforated aluminum face" $
        map (width . section) body == [69,69,95,100] &&
        bores body == 0 : replicate 3 apertures &&
        all (\e -> e.finish.faceMaterial == AnodizedAluminum && e.finish.color == "#14191D")
            (last body).section.profile
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "Outlet flat projection" $ "viewBox=\"0 0 100 100\"" `T.isInfixOf` svg
    case name of
        "Ethernet" -> do
            let ports = [e | p <- inserts, e <- p.section.profile, not (null e.finish.relief)]
            check "Four RJ45 sockets with outward latches" $
                length ports == 4 && map reversed inserts == [False,False,True,True] &&
                T.count "#C77D52" svg == 32
            mapM_ checkEthernet ports
        "C13" -> check "Four recessed C13 inserts, each with three slots" $
            bores inserts == concat (replicate 4 [0,1,3])
        _ -> do
            cup <- loadScene "equipment" "sockets.schuko" "cup"
            check "Shared Schuko cup with two open pin holes" $
                take 3 inserts == map (place (0,0,thickness) False) cup && bores cup == [0,2,1]
            let extra = drop 3 inserts
            if name == "USB"
                then check "Two USB-C sockets with steel liners" $
                    bores extra == [0,1,0,0,1,0] &&
                    [y | Part Plate{profile = edges} (_,y,_) _ <- extra,
                         all ((== Steel) . faceMaterial . finish) edges] == [29,-29]
                else check "Schuko only" (null extra)
    checkGlb meshes triangles parts

checkAT :: T.Text -> Int -> Int -> Int -> Int -> Scene -> IO ()
checkAT suffix keys strips meshes triangles parts = do
    base <- loadScene "equipment" "switches.bottom" "bottom"
    unit <- loadScene "equipment" "switches.at" ("top-" <> suffix)
    check "AT interchangeable head" $
        parts == base ++ map (place (0,0,18.39) False) unit &&
        bounds parts == Just ((-50,-50,0),(50,50,33.5)) &&
        bounds unit == Just ((-50,-50,0),(50,50,15.11))
    let tops = [(p,f) | p <- unit, Edge _ f <- take 1 (drop 2 p.section.profile)]
        bare = [f | (_,f) <- tops, f.faceMaterial == Aluminum]
        coating = [(p,f) | (p,f) <- tops, f.faceMaterial == AnodizedAluminum]
        guides = [z | (Part _ (_,_,z) _, f) <- tops, f.color == "#FFFFFF"]
        screens = [(f.color, map fst f.marking) | (_,f) <- tops, f.faceMaterial == Glass]
    check "AT engraved keys expose aluminum" $
        length bare == keys && all ((== "#E1E3E4") . color) bare && all (null . marking) bare &&
        length [() | (Part Plate{footprint = _:_:_} _ _, _) <- coating] >= keys &&
        and [f.color == "#14191D" && null f.marking && abs (z - 15.05) < 1e-8
            | (Part _ (_,_,z) _,f) <- coating]
    check "AT recessed light guides" $ guides == replicate strips 11.11
    check "AT display is black glass with the Glass indicators" $
        screens == [("#000000", ["#5278FF", "#ED2038"]) | suffix == "4atd"]
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "AT flat projection" $ "#E1E3E4" `T.isInfixOf` svg &&
        ("#5278FF" `T.isInfixOf` svg) == (suffix == "4atd")
    checkGlb meshes triangles parts

checkMixH :: Scene -> IO ()
checkMixH parts = do
    check "MIX-H closed enclosure" $
        bounds parts == Just ((-95,-29.5,0),(95,29.5,42.1))
    let caps z = [(loops, f) | Part Plate{width = 190, footprint = loops, profile = edges}
                                (0,0,h) _ <- parts, h == z, Edge (29.5,t) f <- edges, t > 0]
        bore ((cx,cy),r) ring = length ring == 24 &&
            all (\(x,y) -> abs ((x-cx)^(2::Int)+(y-cy)^(2::Int)-r*r) < 1e-8) ring
        corners = [(-88,22.5),(88,22.5),(-88,-22.5),(88,-22.5)]
        mounts = [(-87.1,-11.9),(-87.1,11.9),(0,4.85),(87.1,-11.9),(87.1,11.9)]
        clamps = [(-81,-20.5),(81,-20.5),(-81,6.5),(81,6.5)]
    case caps 40.1 of
        [(_:holes, f)] -> do
            check "MIX-H four lid bores" $ length holes == 4 &&
                and (zipWith bore (zip corners (repeat 3.3)) holes)
            check "MIX-H lettering from the cover" $
                [map length rings | (_, Contours rings) <- f.marking] == [[20,4,18,12]]
        _ -> fail "Expected a perforated lid"
    case caps 0 of
        [(rim:holes, _)] -> do
            check "MIX-H rear cable entry" $
                all (\p -> p `elem` rim) [(-81,-29.5),(81,-29.5),(-75,-23.5),(75,-23.5),
                                       (-72,-16.5),(72,-16.5)]
            check "MIX-H rear fasteners" $ length holes == 9 &&
                and (zipWith bore (zip mounts (repeat 2.5) ++ zip clamps (repeat 1.8)) holes)
        _ -> fail "Expected a perforated base"
    let posts z h r = [(x,y) | Part Plate{footprint = [_,hole],profile = edges} (x,y,w) _ <- parts,
            w == z, any (\edge -> snd edge.point == h) edges, bore ((0,0),r) hole]
    check "MIX-H stepped screw wells" $
        posts 26.1 14 3.3 == corners && posts 17.6 8.5 1.65 == corners
    let terminals = [p | p@(Part _ (_,_,8.6) _) <- parts]
    check "All nine MIX-H terminals have recessed screws" $
        length terminals == 9 && all (\p -> not (null (p.section.profile !! 2).finish.relief)) terminals
    check "MIX-H board" $
        length [() | Part Plate{width = 180.6} (0,0,7) _ <- parts] == 1
    svg <- either (fail . T.unpack) pure (renderSvg parts)
    check "MIX-H lettering is visible once" $ T.count "#C2BFBD" svg == 1
    checkGlb 17 14276 parts

checkPlate :: IO ()
checkPlate = do
    let rim = [(0,0),(6,0),(6,4),(0,4)]
        hole = [(1,1),(1,3),(3,3),(3,1)]
        area ((x,y),(u,v),(s,t)) = ((u-x)*(t-y)-(v-y)*(s-x))/2
    faces <- either (fail . T.unpack) pure (triangulatePlate [rim,hole])
    check "Plate opening removes cap triangles" $
        all ((> 0) . area) faces && sum (map area faces) == 20
    check "Overlapping and external holes are rejected" $
        isLeft (triangulatePlate [rim,hole,[(2,2),(4,2),(2,3)]]) &&
        isLeft (triangulatePlate [rim,[(7,0),(8,0),(8,1)]])

checkGlb :: Int -> Int -> Scene -> IO ()
checkGlb meshCount triangles parts = do
    glb <- renderGlb parts
    let chunk tag = do
            n <- getWord32le
            k <- getWord32le
            unless (k == tag && n `mod` 4 == 0) (fail "Bad GLB chunk")
            getLazyByteString (fromIntegral n)
        parse = do
            magic <- getWord32le
            version <- getWord32le
            total <- getWord32le
            unless (magic == 0x46546c67 && version == 2 && fromIntegral total == BL.length glb)
                (fail "Bad GLB header")
            json <- chunk 0x4e4f534a
            _ <- chunk 0x004e4942
            done <- isEmpty
            unless done (fail "Extra bytes in GLB")
            pure json
    case runGetOrFail parse glb of
        Left (_,_,msg) -> fail msg
        Right (_,_,json) -> do
            val <- either fail pure (eitherDecode json)
            let inspect = withObject "glTF" $ \obj -> do
                    nodes <- obj .: "nodes"
                    meshes <- obj .: "meshes"
                    attrs <- obj .: "accessors"
                    counts <- traverse (withObject "accessor" (.: "count")) attrs
                    indices <- traverse (withObject "node" (.: "mesh")) nodes
                    materials <- obj .: "materials"
                    finishes <- traverse (withObject "material" $ \m ->
                        m .: "pbrMetallicRoughness" >>= withObject "pbr" (\pbr ->
                            (,) <$> pbr .: "metallicFactor" <*> pbr .: "roughnessFactor")) materials
                    let primitive = withObject "primitive" $ \p -> do
                            i <- p .: "material"
                            attr <- p .: "attributes"
                            pos <- withObject "attributes" (.: "POSITION") attr
                            pure (counts !! pos :: Int, finishes !! i :: (Double, Double))
                        inspectMesh = withObject "mesh" $ \mesh -> do
                            ps <- mesh .: "primitives"
                            traverse primitive (ps :: [Value])
                    groups <- traverse inspectMesh (meshes :: [Value])
                    let instances = [groups !! i | i <- indices]
                    pure (length meshes, map (sum . map fst) instances, map (map snd) instances)
            (numMeshes,counts,finishes) <- either fail pure (parseEither inspect val)
            check "instanced meshes" $ numMeshes == meshCount
            let detail d = d.material : d.wallMaterial : concatMap detail d.children
                edgeFinishes e = e.finish.faceMaterial : concatMap detail e.finish.relief
                declared sec = case sec of
                    Revolution{metallic = True} -> [Metal]
                    Revolution{} -> concatMap edgeFinishes (init sec.profile)
                    Plate{} -> concatMap edgeFinishes sec.profile
                    _ -> sec.endMaterial : concatMap edgeFinishes sec.profile
                expected p = [values | (m,values) <-
                    [(Matte,(0,0.84)), (Glass,(0,0.22)), (Metal,(0.88,0.18)),
                     (AnodizedAluminum,(0.72,0.43)), (Aluminum,(0.90,0.32)),
                     (Plastic,(0,0.62)), (Copper,(0.96,0.27)), (Steel,(0.90,0.22))],
                    m `elem` declared p.section]
                flattened p = p : case p.section of
                    Box{inside = children} -> concatMap flattened children
                    _ -> []
            check ("Each node uses its declared material, triangle count " ++ show triangles) $
                finishes == map expected (concatMap flattened parts)
            check "triangle count" $ sum counts == triangles*3
