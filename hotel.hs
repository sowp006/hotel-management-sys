import System.IO
import Text.Read (readMaybe)

type Room = (Int, String, Bool, String, String, Int)
type History = (Int, String, Int, Int)

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    putStrLn "======================================"
    putStrLn "      HOTEL MANAGEMENT SYSTEM"
    putStrLn "======================================"
    login

login :: IO ()
login = do
    putStr "Enter Admin Username: "
    user <- getLine
    putStr "Enter Password: "
    pass <- getLine

    if user == "admin" && pass == "1234"
    then do
        putStrLn "\nLogin Successful!"
        menu initialRooms []
    else do
        putStrLn "Invalid credentials!\n"
        login

initialRooms :: [Room]
initialRooms =
    [ (101,"Standard",False,"","",0)
    , (102,"Standard",False,"","",0)
    , (103,"Deluxe",False,"","",0)
    , (104,"Deluxe",False,"","",0)
    , (105,"Suite",False,"","",0)
    , (106,"Suite",False,"","",0)
    , (201,"Standard",False,"","",0)
    , (202,"Deluxe",False,"","",0)
    , (203,"Suite",False,"","",0)
    ]

menu :: [Room] -> [History] -> IO ()
menu rooms history = do
    putStrLn "\n========= MENU ========="
    putStrLn "1. View All Rooms"
    putStrLn "2. Book Room"
    putStrLn "3. Checkout"
    putStrLn "4. Available Rooms"
    putStrLn "5. Search Room"
    putStrLn "6. Filter by Type"
    putStrLn "7. Total Revenue"
    putStrLn "8. Booking History"
    putStrLn "9. Exit"
    putStr "Enter choice: "

    choice <- getLine

    case choice of
        "1" -> viewRooms rooms >> menu rooms history
        "2" -> do r <- bookRoom rooms; menu r history
        "3" -> do (r,h) <- checkoutRoom rooms history; menu r h
        "4" -> viewAvailable rooms >> menu rooms history
        "5" -> searchRoom rooms >> menu rooms history
        "6" -> filterRooms rooms >> menu rooms history
        "7" -> totalRevenue history >> menu rooms history
        "8" -> showHistory history >> menu rooms history
        "9" -> putStrLn "Thank you!"
        _   -> putStrLn "Invalid choice!" >> menu rooms history

viewRooms :: [Room] -> IO ()
viewRooms rooms = do
    putStrLn "\nROOM STATUS:"
    mapM_ printRoom rooms

printRoom :: Room -> IO ()
printRoom (num, typ, booked, name, _, days) =
    putStrLn $
        "Room " ++ show num ++ " (" ++ typ ++ ") - " ++
        if booked
        then "Booked | " ++ name ++ " | Days: " ++ show days
        else "Available"

viewAvailable :: [Room] -> IO ()
viewAvailable rooms =
    mapM_ printRoom (filter (\(_,_,b,_,_,_) -> not b) rooms)

searchRoom :: [Room] -> IO ()
searchRoom rooms = do
    putStr "Enter room number: "
    n <- getLine
    case readMaybe n of
        Nothing -> putStrLn "Invalid input"
        Just num ->
            mapM_ printRoom (filter (\(r,_,_,_,_,_) -> r == num) rooms)

filterRooms :: [Room] -> IO ()
filterRooms rooms = do
    putStr "Enter type (Standard/Deluxe/Suite): "
    t <- getLine
    mapM_ printRoom (filter (\(_,typ,_,_,_,_) -> typ == t) rooms)

bookRoom :: [Room] -> IO [Room]
bookRoom rooms = do
    putStr "Enter room number: "
    n <- getLine

    case readMaybe n of
        Nothing -> putStrLn "Invalid!" >> return rooms
        Just num -> do
            if any (\(r,_,b,_,_,_) -> r == num && b) rooms
            then putStrLn "Already booked!" >> return rooms
            else do
                putStr "Name: "
                name <- getLine
                putStr "Phone: "
                phone <- getLine
                putStr "Days: "
                d <- getLine

                case readMaybe d of
                    Nothing -> putStrLn "Invalid days!" >> return rooms
                    Just days -> do
                        putStrLn "Booking Confirmed!"
                        return $ map (\(r,t,b,nm,p,dys) ->
                            if r == num then (r,t,True,name,phone,days)
                            else (r,t,b,nm,p,dys)) rooms

checkoutRoom :: [Room] -> [History] -> IO ([Room],[History])
checkoutRoom rooms history = do
    putStr "Enter room number: "
    n <- getLine

    case readMaybe n of
        Nothing -> putStrLn "Invalid!" >> return (rooms,history)
        Just num -> do
            let room = filter (\(r,_,_,_,_,_) -> r == num) rooms
            case room of
                [(r,t,True,name,phone,days)] -> do
                    let rate = calculateRate t
                    let discount = if days > 5 then 0.1 else 0
                    let total = floor (fromIntegral (rate * days) * (1 - discount))

                    putStrLn "\n======= INVOICE ======="
                    putStrLn $ "Name   : " ++ name
                    putStrLn $ "Phone  : " ++ phone
                    putStrLn $ "Room   : " ++ show r
                    putStrLn $ "Type   : " ++ t
                    putStrLn $ "Days   : " ++ show days
                    putStrLn $ "Rate   : Rs." ++ show rate
                    putStrLn $ "Discount: " ++ show (discount*100) ++ "%"
                    putStrLn $ "Total  : Rs." ++ show total
                    putStrLn "======================="

                    let newHistory = (r,name,days,total):history

                    return ( map (\(r',t',b,nm,p,dys) ->
                                if r' == r then (r',t',False,"","",0)
                                else (r',t',b,nm,p,dys)) rooms
                           , newHistory)

                _ -> putStrLn "Invalid!" >> return (rooms,history)

totalRevenue :: [(Int, String, Int, Int)] -> IO ()
totalRevenue history = do
    let total = sum (map (\(_,_,_,amt) -> amt) history)
    putStrLn ("Total Revenue: " ++ show total)

showHistory :: [History] -> IO ()
showHistory history = do
    putStrLn "\nBOOKING HISTORY:"
    mapM_ (\(r,n,d,a) ->
        putStrLn $ "Room " ++ show r ++ " | " ++ n ++ " | Days: " ++ show d ++ " | Paid: Rs." ++ show a
        ) history

calculateRate :: String -> Int
calculateRate t
    | t == "Standard" = 1500
    | t == "Deluxe"   = 3000
    | t == "Suite"    = 5000
    | otherwise       = 1000