{- 
    takes in a tsv file of authors and their affiliations 
    then spits out (in latex?) a numbered author-affiliation list suitable for publications
-}

import Data.List (nub, sort)
import Data.Map (Map, fromList, lookup)
import Data.List.Split (splitOn)
import System.Environment (getArgs)
import System.Exit (die)

data AuthorAndAffiliation = AuthorAndAffiliation String [String]
    deriving (Eq, Show) 

data TSVFile = [[String]]
    deriving (Eq, Show)

getAffiliationOrder :: [AuthorAndAffiliation] -> Map String Int
getAffiliationOrder authors = fromList $ zip (nub $ concatMap (\(AuthorAndAffiliation _ affs) -> affs) authors) [1..]

authorString :: AuthorAndAffiliation -> Map String Int -> String
authorString (AuthorAndAffiliation author affils) dict = "\\author[" ++ intStr affils ++ "]" ++ "{" ++ author ++ "}"
    where 
        intStr []        = ""
        intStr [a]       =  show $ lookup a dict
        intStr (a:as)    =  show $ (lookup a dict) ++ "," ++ intStr as

affilString :: Map String Int -> String

getInputFileNameFromArgs :: [String] -> Maybe String
getInputFileNameFromArgs [x] = Just x
getInputFileNameFromArgs _ = Nothing

parseTSV :: String -> TSVFile 
parseTSV contents = map (splitOn '\t') (lines contents)
-- what if there are no afills

main :: IO ()
main = do
    args <- getArgs
    let inputFileName = getInputFileNameFromArgs args
    case inputFileName of
        Nothing -> die "Usage: affiliationManager <input-file>"
        Just fileName -> do
            contents <- readFile fileName
            let tsv = parseTSV contents
            let authors_and_affils = map (\(author:affils) -> AuthorAndAffiliation author affils) tsv
            let affilOrder = getAffiliationOrder authors_and_affils
            mapM_ (\a -> putStrLn $ authorString a affilOrder) authors_and_affils 



