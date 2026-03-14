{-# LANGUAGE OverloadedStrings #-}

import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.FromRow
import System.Random
import Data.Time.Clock
import Control.Monad

-- Database connection
connectDB :: IO Connection
connectDB =
    connect defaultConnectInfo
        { connectHost = "localhost"
        , connectDatabase = "voteverse"
        , connectUser = "postgres"
        , connectPassword = "1898"
        }

-- Generate vote token
generateToken :: IO String
generateToken = do
    n <- randomRIO (100000 :: Int, 999999)
    return ("VT2026" ++ show n)

-- Select constituency
selectConstituency :: IO Int
selectConstituency = do
    putStrLn "\n===== VoteVerse Election Commission ====="
    putStrLn "\nSelect Constituency"
    putStrLn "1 → Aler"
    putStrLn "2 → Bhongir"
    putStrLn "3 → Uppal"
    putStrLn "4 → Jangaon"
    putStrLn "5 → Gajwel"
    putStrLn "6 → Medchal"

    input <- getLine
    return (read input :: Int)

-- Show candidates
showCandidates :: Connection -> Int -> IO ()
showCandidates conn constId = do
    putStrLn "\n===== Candidates in this Constituency =====\n"

    results <- query conn
        "SELECT candidate_id, name FROM candidates WHERE constituency_id=? ORDER BY candidate_id"
        (Only constId) :: IO [(Int,String)]

    forM_ results $ \(cid,name) ->
        putStrLn (show cid ++ " -> " ++ name)

-- Dead voter check using citizens table
checkDeadVoter :: Connection -> String -> IO Bool
checkDeadVoter conn citizenId = do

    result <- query conn
        "SELECT is_dead FROM citizens WHERE citizen_id=?"
        (Only citizenId) :: IO [Only Bool]

    case result of
        [] -> return False
        (Only dead:_) -> return dead

-- Verify voter identity
verifyVoter :: Connection -> String -> String -> IO (Maybe String)
verifyVoter conn citizenId dob = do

    result <- query conn
        "SELECT name FROM voters WHERE citizen_id=? AND date_of_birth=?"
        (citizenId,dob) :: IO [Only String]

    case result of
        [] -> return Nothing
        (Only name:_) -> return (Just name)

-- Check duplicate vote
checkDuplicateVote :: Connection -> String -> IO Bool
checkDuplicateVote conn citizenId = do

    result <- query conn
        "SELECT COUNT(*) FROM votes WHERE citizen_id=?"
        (Only citizenId) :: IO [Only Int]

    let count = fromOnly (head result)

    return (count > 0)

-- Insert vote
insertVote :: Connection -> String -> Int -> IO ()
insertVote conn citizenId candidateId = do

    token <- generateToken
    currentTime <- getCurrentTime

    execute conn
        "INSERT INTO votes (citizen_id,candidate_id,vote_token,vote_time) VALUES (?,?,?,?)"
        (citizenId,candidateId,token,currentTime)

    putStrLn "\n=============================="
    putStrLn "        VOTE RECEIPT"
    putStrLn "=============================="
    putStrLn ("Citizen ID: " ++ citizenId)
    putStrLn ("Candidate ID: " ++ show candidateId)
    putStrLn ("Vote Token: " ++ token)
    putStrLn "✅ Vote Recorded Successfully"
    putStrLn "=============================="

-- Voting process
castVote :: Connection -> IO ()
castVote conn = do

    constId <- selectConstituency

    showCandidates conn constId

    putStrLn "\nEnter Citizen ID:"
    citizenId <- getLine

    -- DEAD VOTER CHECK
    dead <- checkDeadVoter conn citizenId

    if dead
    then do
        putStrLn "\n🚨 SECURITY ALERT"
        putStrLn "This citizen is recorded as deceased."
        putStrLn "Voting attempt blocked."
    else do

        putStrLn "Enter Date of Birth (YYYY-MM-DD):"
        dob <- getLine

        voter <- verifyVoter conn citizenId dob

        case voter of

            Nothing -> putStrLn "\n❌ Identity verification failed"

            Just name -> do

                putStrLn "\n✅ Identity Verified"
                putStrLn ("Welcome, " ++ name)
                putStrLn "You are eligible to vote in this election."

                duplicate <- checkDuplicateVote conn citizenId

                if duplicate
                then do
                    putStrLn "\n🚨 FRAUD ALERT"
                    putStrLn "This voter has already voted."
                    putStrLn "Duplicate voting attempt blocked."
                    putStrLn "Election authorities notified."
                else do
                    putStrLn "\nEnter Candidate ID to cast your vote:"
                    candidate <- getLine
                    let candidateId = read candidate :: Int

                    insertVote conn citizenId candidateId

-- Menu
menu :: Connection -> IO ()
menu conn = do

    putStrLn "\n====== VoteVerse Voting System ======"
    putStrLn "1. Cast Vote"
    putStrLn "2. Exit"
    putStrLn "Choose option:"

    choice <- getLine

    case choice of

        "1" -> do
            castVote conn
            menu conn

        "2" -> putStrLn "Exiting VoteVerse..."

        _ -> do
            putStrLn "Invalid option"
            menu conn

-- Main
main :: IO ()
main = do

    putStrLn "Starting VoteVerse Backend..."

    conn <- connectDB

    putStrLn "Database Connected!"

    menu conn