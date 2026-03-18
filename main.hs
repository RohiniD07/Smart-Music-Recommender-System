import System.IO
import Data.List
import Data.Char

data Song = Song
  { title  :: String
  , artist :: String
  , mood   :: String
  , genre  :: String
  , rating :: Int
  }

-- Convert string to lowercase
toLowerString :: String -> String
toLowerString = map toLower

songs :: [Song]
songs =
  [
  Song "Happy" "Pharrell Williams" "happy" "Pop" 5,
  Song "Walking on Sunshine" "Katrina and the Waves" "happy" "Pop" 4,
  Song "Good Time" "Owl City" "happy" "Pop" 4,
  Song "Best Day of My Life" "American Authors" "happy" "Indie Rock" 4,
  Song "Can't Stop the Feeling" "Justin Timberlake" "happy" "Pop" 5,

  Song "Someone Like You" "Adele" "sad" "Soul" 5,
  Song "Fix You" "Coldplay" "sad" "Alternative" 5,
  Song "Let Her Go" "Passenger" "sad" "Folk" 4,
  Song "Stay With Me" "Sam Smith" "sad" "Soul" 4,
  Song "All I Want" "Kodaline" "sad" "Indie" 4,

  Song "Eye of the Tiger" "Survivor" "motivated" "Rock" 5,
  Song "Hall of Fame" "The Script" "motivated" "Pop Rock" 4,
  Song "Stronger" "Kanye West" "motivated" "Hip Hop" 4,
  Song "Remember the Name" "Fort Minor" "motivated" "Rap" 5,

  Song "Weightless" "Marconi Union" "relaxed" "Ambient" 5,
  Song "Let It Be" "The Beatles" "relaxed" "Classic Rock" 5,
  Song "Perfect Day" "Lou Reed" "relaxed" "Soft Rock" 4,

  Song "Perfect" "Ed Sheeran" "romantic" "Pop" 5,
  Song "All of Me" "John Legend" "romantic" "R&B" 5,
  Song "Thinking Out Loud" "Ed Sheeran" "romantic" "Pop" 5,
  Song "Just The Way You Are" "Bruno Mars" "romantic" "Pop" 4,

  Song "Blinding Lights" "The Weeknd" "energetic" "Synth Pop" 5,
  Song "Shake It Off" "Taylor Swift" "energetic" "Pop" 4,
  Song "Uptown Funk" "Bruno Mars" "energetic" "Funk" 5,
  Song "Thunder" "Imagine Dragons" "energetic" "Rock" 4,

  -- Tamil Songs
  Song "Vaathi Coming" "Anirudh Ravichander" "energetic" "Tamil" 5,
  Song "Rowdy Baby" "Dhanush" "happy" "Tamil" 5,
  Song "Arabic Kuthu" "Anirudh Ravichander" "energetic" "Tamil" 5,
  Song "Munbe Vaa" "A.R Rahman" "romantic" "Tamil Melody" 5,
  Song "Thalli Pogathey" "Sid Sriram" "sad" "Tamil Melody" 5,
  Song "Why This Kolaveri Di" "Dhanush" "sad" "Tamil" 4,
  Song "Nenjukkul Peidhidum" "Hariharan" "romantic" "Tamil Melody" 5,
  Song "Enjoy Enjaami" "Dhee" "happy" "Tamil Indie" 5
  ]

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    startSystem [] []

startSystem :: [String] -> [Song] -> IO ()
startSystem moodHistory playlist = do
    putStrLn ""
    putStrLn "SMART MUSIC RECOMMENDER"
    putStrLn "1. Enter your mood"
    putStrLn "2. Search songs by genre"
    putStrLn "3. View playlist"
    putStrLn "4. Add song to playlist"
    putStrLn "5. Display all songs"
    putStrLn "6. View mood history"
    putStrLn "7. Song statistics"
    putStrLn "8. Exit"
    putStr "Enter choice: "

    choice <- getLine

    case choice of
        "1" -> moodInput moodHistory playlist
        "2" -> searchGenre moodHistory playlist
        "3" -> showPlaylist moodHistory playlist
        "4" -> addSongToPlaylist moodHistory playlist
        "5" -> displayAllSongs moodHistory playlist
        "6" -> showHistory moodHistory playlist
        "7" -> showStats moodHistory playlist
        "8" -> putStrLn "Goodbye!"
        _   -> do
            putStrLn "Invalid option"
            startSystem moodHistory playlist


displayMoods :: IO ()
displayMoods = do
    putStrLn ""
    putStrLn "Available Moods:"
    let moods = nub (map mood songs)
    mapM_ putStrLn moods


displayGenres :: IO ()
displayGenres = do
    putStrLn ""
    putStrLn "Available Genres:"
    let genres = nub (map genre songs)
    mapM_ putStrLn genres


moodInput :: [String] -> [Song] -> IO ()
moodInput history playlist = do
    displayMoods

    putStrLn ""
    putStrLn "Describe your mood:"
    input <- getLine

    let detectedMood = detectMood input
    let newHistory = history ++ [detectedMood]

    putStrLn ("Detected mood: " ++ detectedMood)

    let results = filter (\s -> mood s == detectedMood) songs

    if null results
        then do
            putStrLn "No songs found."
            startSystem newHistory playlist
        else do
            putStrLn ""
            putStrLn "Recommended Songs:"
            showSongs results

            putStrLn ""
            putStr "Enter song number to add to playlist (0 to skip): "
            num <- getLine
            let n = read num :: Int

            if n > 0 && n <= length results
                then do
                    let song = results !! (n-1)
                    putStrLn ("Added to playlist: " ++ title song)
                    startSystem newHistory (playlist ++ [song])
                else startSystem newHistory playlist


searchGenre :: [String] -> [Song] -> IO ()
searchGenre history playlist = do
    displayGenres

    putStrLn ""
    putStr "Enter genre: "
    g <- getLine

    let userGenre = toLowerString g
    let results = filter (\s -> toLowerString (genre s) == userGenre) songs

    if null results
        then putStrLn "No songs found."
        else showSongs results

    startSystem history playlist


addSongToPlaylist :: [String] -> [Song] -> IO ()
addSongToPlaylist history playlist = do
    putStrLn ""
    putStrLn "All Songs:"
    showSongs songs

    putStr "Enter song number to add: "
    num <- getLine
    let n = read num :: Int

    if n > 0 && n <= length songs
        then do
            let song = songs !! (n-1)
            putStrLn ("Added to playlist: " ++ title song)
            startSystem history (playlist ++ [song])
        else do
            putStrLn "Invalid number"
            startSystem history playlist


displayAllSongs :: [String] -> [Song] -> IO ()
displayAllSongs history playlist = do
    putStrLn ""
    putStrLn "All Available Songs:"
    showSongs songs
    startSystem history playlist


showPlaylist :: [String] -> [Song] -> IO ()
showPlaylist history playlist = do
    putStrLn ""
    putStrLn "Your Playlist:"
    showSongs playlist
    startSystem history playlist


showHistory :: [String] -> [Song] -> IO ()
showHistory history playlist = do
    putStrLn ""
    putStrLn "Mood History:"
    mapM_ putStrLn history
    startSystem history playlist


showStats :: [String] -> [Song] -> IO ()
showStats history playlist = do
    putStrLn ("Total Songs: " ++ show (length songs))
    startSystem history playlist


detectMood :: String -> String
detectMood text
    | any (`isInfixOf` lowerText) ["sad","cry","upset"] = "sad"
    | any (`isInfixOf` lowerText) ["happy","joy","great"] = "happy"
    | any (`isInfixOf` lowerText) ["relax","calm"] = "relaxed"
    | any (`isInfixOf` lowerText) ["love","romance"] = "romantic"
    | any (`isInfixOf` lowerText) ["energy","excited"] = "energetic"
    | otherwise = "motivated"
  where
    lowerText = toLowerString text


showSongs :: [Song] -> IO ()
showSongs list = showSongsHelper list 1


showSongsHelper :: [Song] -> Int -> IO ()
showSongsHelper [] _ = return ()
showSongsHelper (Song t a m g r : xs) n = do
    putStrLn (show n ++ ". " ++ t ++ " - " ++ a ++ " | Mood: " ++ m ++ " | Genre: " ++ g ++ " | Rating: " ++ show r)
    showSongsHelper xs (n+1)
