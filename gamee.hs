import System.IO
import Data.Time.Clock.POSIX (getPOSIXTime)

data Player = Player
    { health :: Int
    , inventory :: [String]
    } deriving Show

main :: IO ()
main = do
    putStrLn "======================================"
    putStrLn "      HASKELL ADVENTURE QUEST"
    putStrLn "======================================"
    putStrLn "You wake up in a mysterious forest."
    putStrLn "Your mission: Find the hidden treasure."
    let player = Player 100 []
    forest player

-- SIMPLE RANDOM NUMBER GENERATOR
randomNumber :: Int -> Int -> IO Int
randomNumber min max = do
    time <- getPOSIXTime
    let seed = round (time * 1000)
    return (min + seed `mod` (max - min + 1))

-- FOREST AREA
forest :: Player -> IO ()
forest player = do
    putStrLn "\nYou are in the forest."
    putStrLn "1. Go to the cave"
    putStrLn "2. Go to the river"
    putStrLn "3. Check inventory"
    choice <- getLine

    case choice of
        "1" -> cave player
        "2" -> river player
        "3" -> do
            putStrLn ("Inventory: " ++ show (inventory player))
            forest player
        _ -> do
            putStrLn "Invalid choice!"
            forest player

-- CAVE
cave :: Player -> IO ()
cave player = do
    putStrLn "\nYou enter a dark cave..."
    putStrLn "A goblin appears!"
    battle player

-- BATTLE
battle :: Player -> IO ()
battle player = fight player 30

fight :: Player -> Int -> IO ()
fight player enemyHealth
    | health player <= 0 = do
        putStrLn "You died! Game Over."
        restart

    | enemyHealth <= 0 = do
        putStrLn "You defeated the goblin!"
        let newInventory = "sword" : inventory player
        let newPlayer = player {inventory = newInventory}
        putStrLn "You obtained a sword!"
        treasureRoom newPlayer

    | otherwise = do
        putStrLn "\nChoose action:"
        putStrLn "1. Attack"
        putStrLn "2. Run"
        choice <- getLine

        case choice of
            "1" -> do
                playerDamage <- randomNumber 5 15
                enemyDamage <- randomNumber 3 10

                let newEnemy = enemyHealth - playerDamage
                let newHealth = health player - enemyDamage

                putStrLn ("You dealt " ++ show playerDamage ++ " damage.")
                putStrLn ("Enemy dealt " ++ show enemyDamage ++ " damage.")

                let newPlayer = player {health = newHealth}

                fight newPlayer newEnemy

            "2" -> forest player

            _ -> fight player enemyHealth

-- RIVER
river :: Player -> IO ()
river player = do
    putStrLn "\nYou reach a river."
    putStrLn "You see something shiny."
    putStrLn "1. Pick it up"
    putStrLn "2. Ignore and return"

    choice <- getLine

    case choice of
        "1" -> do
            putStrLn "You found a potion!"
            let newInventory = "potion" : inventory player
            let newPlayer = player {inventory = newInventory}
            forest newPlayer

        "2" -> forest player

        _ -> river player

-- TREASURE ROOM
treasureRoom :: Player -> IO ()
treasureRoom player = do
    putStrLn "\nYou move deeper into the cave..."
    putStrLn "You found the treasure chamber!"
    putStrLn "Congratulations! You Win!"
    restart

-- RESTART
restart :: IO ()
restart = do
    putStrLn "\nPlay again? (y/n)"
    ans <- getLine
    if ans == "y"
        then main
        else putStrLn "Thanks for playing!"