Alexander Slack
  February 19, 2025

data Shape = Circle Double
    | Rectangle Double Double
    | Triangle Double Double Double
    | Pentagon Double
    | Hexagon Double

calcArea :: Shape -> Double
calcArea (Circle r) = (pi * r * r)
calcArea (Rectangle b h) = (b * h)
calcArea (Triangle a b c) = (let s = ((a + b + c) / 2) in sqrt(s * (s-a) * (s-b) * (s-c)))
calcArea (Pentagon s) = ((1 / 4) * sqrt(5 * (5 + (2 * sqrt(5)))) * s * s)
calcArea (Hexagon s) = (((3 * sqrt(3)) / 2) * s * s)

calcPerim :: Shape -> Double
calcPerim (Circle r) = (2 * pi * r)
calcPerim (Rectangle b h) = ((2 * b) + (2 * h))
calcPerim (Triangle a b c) = (a + b + c)
calcPerim (Pentagon s) = (5 * s)
calcPerim (Hexagon s) = (6 * s)

calcVolume :: Shape -> Double  --Hardcoded height set to 5 for all 3D Shapes
calcVolume (Circle r) = ((4 / 3) * pi * r * r * r)
calcVolume (Rectangle b w) = let h = 5 in (b * w * h)
calcVolume (Triangle a b c) = let h = 5 in ((let s = ((a + b + c) / 2) in sqrt(s * (s-a) * (s-b) * (s-c))) * (h / 3))
calcVolume (Pentagon s) = let h = 5 in (((1 / 4) * sqrt(5 * (5 + (2 * sqrt(5)))) * s * s) * h)
calcVolume (Hexagon s) = let h = 5 in ((((3 * sqrt(3)) / 2) * s * s) * h)

totalArea :: [Shape] -> Double
totalArea xs = sum (map calcArea xs)

totalPerimeter :: [Shape] -> Double
totalPerimeter xs = sum (map calcPerim xs)

totalVolume :: [Shape] -> Double
totalVolume xs = sum (map calcVolume xs)

-- Create a simple main program
main :: IO ()
main = do
    -- Hardcoded list of shapes
    let shapes = [Circle 10, Rectangle 5 8, Triangle 3 4 5, Pentagon 6, Hexagon 9]
    
    -- Print out the area and perimeter of each shape
    putStrLn "Shape Areas:"
    let areas = map calcArea shapes
    putStrLn (show areas)

    putStrLn "\nShape Perimeters:"
    let perims = map calcPerim shapes
    putStrLn (show perims)

    putStrLn "\nShape Volumes:"
    let volumes = map calcVolume shapes
    putStrLn (show volumes)
    
    -- Print out the total area and perimeter of all shapes
    putStrLn "\nTotal Area of All Shapes:"
    print (totalArea shapes)
    
    putStrLn "Total Perimeter of All Shapes:"

    print (totalPerimeter shapes)

    putStrLn "Total volume of All Shapes:"
    print (totalVolume shapes)