import Data.IORef
import Control.Monad
import Text.Printf
import Text.Read (readMaybe)

candidates :: [String]
candidates = ["Alice","Bob","Charlie"]

adminUser :: String
adminUser = "admin"

adminPass :: String
adminPass = "1234"

showCandidates :: IO ()
showCandidates = do
    putStrLn "\n--- Candidate List ---"
    forM_ (zip [1..] candidates) $ \(i,name) ->
        putStrLn (show i ++ ". " ++ name)

registerVoter :: IORef [String] -> IO ()
registerVoter voterDB = do
    putStrLn "Enter Voter ID:"
    vid <- getLine
    voters <- readIORef voterDB

    if vid `elem` voters
        then putStrLn "Voter already registered!"
        else do
            writeIORef voterDB (vid:voters)
            putStrLn "Voter registered successfully!"

castVote :: IORef [Int] -> IORef [String] -> IORef [String] -> IO ()
castVote votesRef voterDB votedDB = do
    putStrLn "Enter Voter ID:"
    vid <- getLine
    voters <- readIORef voterDB
    voted <- readIORef votedDB

    if not (vid `elem` voters) then
        putStrLn "Voter not registered!"
    else if vid `elem` voted then
        putStrLn "You have already voted!"
    else do
        showCandidates
        putStrLn "Enter candidate number:"
        input <- getLine

        case readMaybe input :: Maybe Int of
            Nothing -> putStrLn "Invalid input!"
            Just num ->
                if num >= 1 && num <= length candidates then do
                    votes <- readIORef votesRef
                    let newVotes =
                            take (num-1) votes
                            ++ [votes !! (num-1) + 1]
                            ++ drop num votes

                    writeIORef votesRef newVotes
                    writeIORef votedDB (vid:voted)

                    putStrLn "Vote recorded successfully!"
                else
                    putStrLn "Invalid candidate!"

showResults :: IORef [Int] -> IO ()
showResults votesRef = do
    votes <- readIORef votesRef
    let total = sum votes

    putStrLn "\n--- Voting Results ---"

    forM_ (zip candidates votes) $ \(name,v) -> do
        let percent :: Double
            percent =
                if total == 0
                    then 0
                    else (fromIntegral v / fromIntegral total) * 100

        printf "%s : %d votes (%.2f%%)\n" name v percent

declareWinner :: IORef [Int] -> IO ()
declareWinner votesRef = do
    votes <- readIORef votesRef
    let maxVote = maximum votes

    putStrLn "\nWinner:"
    forM_ (zip candidates votes) $ \(name,v) ->
        when (v == maxVote) (putStrLn name)

adminPanel :: IORef [Int] -> IO ()
adminPanel votesRef = do
    putStrLn "Admin Username:"
    u <- getLine
    putStrLn "Admin Password:"
    p <- getLine

    if u == adminUser && p == adminPass then do
        putStrLn "\nAdmin Access Granted"
        showResults votesRef
        declareWinner votesRef
    else
        putStrLn "Invalid admin login!"

menu :: IORef [Int] -> IORef [String] -> IORef [String] -> IO ()
menu votesRef voterDB votedDB = do
    putStrLn "\n===== Electronic Voting System ====="
    putStrLn "1. Register Voter"
    putStrLn "2. Show Candidates"
    putStrLn "3. Cast Vote"
    putStrLn "4. Admin Panel"
    putStrLn "5. Exit"
    putStrLn "Enter choice:"

    choice <- getLine

    case choice of
        "1" -> do
            registerVoter voterDB
            menu votesRef voterDB votedDB

        "2" -> do
            showCandidates
            menu votesRef voterDB votedDB

        "3" -> do
            castVote votesRef voterDB votedDB
            menu votesRef voterDB votedDB

        "4" -> do
            adminPanel votesRef
            menu votesRef voterDB votedDB

        "5" -> putStrLn "System Closed."

        _ -> do
            putStrLn "Invalid choice!"
            menu votesRef voterDB votedDB

main :: IO ()
main = do
    votesRef <- newIORef [0,0,0]
    voterDB <- newIORef []
    votedDB <- newIORef []
    menu votesRef voterDB votedDB
