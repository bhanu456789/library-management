data Book = Book Int String Bool deriving (Show)

-- Display a book
displayBook :: Book -> IO ()
displayBook (Book id title issued) =
  putStrLn (show id ++ " | " ++ title ++ " | Issued: " ++ show issued)

-- Display all books
displayAll :: [Book] -> IO ()
displayAll = mapM_ displayBook

-- Add book
addBook :: [Book] -> IO [Book]
addBook books = do
  putStrLn "Enter Book ID:"
  id <- readLn
  putStrLn "Enter Book Title:"
  title <- getLine
  let newBook = Book id title False
  return (books ++ [newBook])

-- Search book
searchBook :: [Book] -> IO ()
searchBook books = do
  putStrLn "Enter Book ID:"
  id <- readLn
  let result = filter (\(Book bid _ _) -> bid == id) books
  if null result
     then putStrLn "Book not found"
     else displayAll result

-- Issue book
issueBook :: [Book] -> IO [Book]
issueBook books = do
  putStrLn "Enter Book ID to issue:"
  id <- readLn
  let updated = map (\(Book bid title issued) ->
                     if bid == id then Book bid title True
                     else Book bid title issued) books
  putStrLn "Book issued if available."
  return updated

-- Return book
returnBook :: [Book] -> IO [Book]
returnBook books = do
  putStrLn "Enter Book ID to return:"
  id <- readLn
  let updated = map (\(Book bid title issued) ->
                     if bid == id then Book bid title False
                     else Book bid title issued) books
  putStrLn "Book returned."
  return updated

-- Menu
menu :: [Book] -> IO ()
menu books = do
  putStrLn "\n===== Library Management System ====="
  putStrLn "1. Add Book"
  putStrLn "2. View All Books"
  putStrLn "3. Search Book"
  putStrLn "4. Issue Book"
  putStrLn "5. Return Book"
  putStrLn "6. Exit"

  putStrLn "Enter choice:"
  choice <- readLn

  case choice of
    1 -> do
      newList <- addBook books
      menu newList

    2 -> do
      displayAll books
      menu books

    3 -> do
      searchBook books
      menu books

    4 -> do
      newList <- issueBook books
      menu newList

    5 -> do
      newList <- returnBook books
      menu newList

    6 -> putStrLn "Exiting..."

    _ -> do
      putStrLn "Invalid choice"
      menu books

-- Main function
main :: IO ()
main = do
  putStrLn "Welcome to Library Management System"
  menu []
