--  El tipo de datos BinarySearchTree, el cual debe poder mostrarse y compararse

data BinarySearchTree = BinarySearchTree {
    raiz :: Int
    , subarbolIzquierdo :: Maybe BinarySearchTree
    , subarbolDerecho :: Maybe BinarySearchTree
} deriving (Show,Eq)

--  bstLeft: Esta funci´on devuelve el sub´arbol izquierdo de un nodo, o Nothing si el nodo est´a vac´ıo.

bstLeftAux :: Int -> Maybe BinarySearchTree -> Maybe BinarySearchTree
bstLeftAux _ Nothing = Nothing
bstLeftAux key (Just sai)
    | key < (raiz sai) = bstLeftAux key (subarbolIzquierdo sai)
    | key == (raiz sai) = subarbolIzquierdo sai
    | otherwise = Nothing

bstLeft :: Int -> BinarySearchTree -> Maybe BinarySearchTree 
bstLeft key arbol = bstLeftAux key (subarbolIzquierdo arbol)

-- bstRight: Esta funci´on devuelve el sub´arbol derecho de un nodo, o Nothing si el nodo est´a vac´ıo.

bstRightAux :: Int -> Maybe BinarySearchTree -> Maybe BinarySearchTree
bstRightAux _ Nothing = Nothing
bstRightAux key (Just sad)
    | key > (raiz sad) = bstRightAux key (subarbolDerecho sad)
    | key == (raiz sad) = subarbolDerecho sad
    | otherwise = Nothing

bstRight :: Int -> BinarySearchTree -> Maybe BinarySearchTree 
bstRight key arbol = bstRightAux key (subarbolDerecho arbol)

-- bstValue: Esta funci´on devuelve el valor de un nodo, o Nothing si el nodo est´a vac´ıo.
bstValueAux :: Int -> Maybe BinarySearchTree -> Maybe Int
bstValueAux _ Nothing = Nothing
bstValueAux key (Just subarbol)
    | key > (raiz subarbol) = bstValueAux key (subarbolDerecho subarbol)
    | key < (raiz subarbol) = bstValueAux key (subarbolIzquierdo subarbol)
    | otherwise = (Just (raiz subarbol))

bstValue :: Int -> BinarySearchTree -> Maybe Int
bstValue key arbol
    | key > (raiz arbol) = bstValueAux key (subarbolDerecho arbol)
    | key < (raiz arbol) = bstValueAux key (subarbolIzquierdo arbol)
    | otherwise = (Just (raiz arbol))

-- empty: Esta funci´on devuelve un ´arbol vac´ıo.

--  fromList: Esta funci´on toma una lista de valores y construye un ´arbol de b´usqueda binaria insertando cada elemento de la lista en el ´arbol.

