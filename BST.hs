data BST a
  = Empty
  | Node a (BST a) (BST a)
  deriving (Show, Eq)


insertBST :: Ord a => a -> BST a -> BST a
insertBST x Empty = Node x Empty Empty
insertBST x (Node v left right)
  | x < v = Node v (insertBST x left) right
  | x > v = Node v left (insertBST x right)
  | otherwise = Node v left right   -- to ignore duplicates (if any exists)


searchBST :: Ord a => a -> BST a -> Maybe a
searchBST _ Empty = Nothing
searchBST x (Node v left right)
  | x == v = Just v
  | x < v = searchBST x left
  | otherwise = searchBST x right


buildBST :: Ord a => [a] -> BST a
buildBST [] = Empty
buildBST (x:xs) = insertBST x (buildBST xs)


preorderBST :: BST a -> [a]
preorderBST Empty = []
preorderBST (Node v left right) =  [v] ++ preorderBST left ++ preorderBST right
