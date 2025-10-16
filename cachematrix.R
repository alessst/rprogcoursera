# #############################################################################
#
# Ficheiro: cachematrix.R
#
# Este ficheiro contém um par de funções que armazenam em cache (cache)
# a inversa de uma matriz para evitar cálculos repetidos.
#
# #############################################################################


# -----------------------------------------------------------------------------
# Função 1: makeCacheMatrix
# -----------------------------------------------------------------------------
# Esta função cria um objeto "matriz" especial. Na realidade, é uma lista
# que contém um conjunto de funções para:
# 1. set: Definir a matriz
# 2. get: Obter a matriz
# 3. setinverse: Definir a inversa da matriz (guardar na cache)
# 4. getinverse: Obter a inversa da matriz (recuperar da cache)
#
# Argumentos:
#   x: uma matriz quadrada invertível (opcional, por defeito é uma matriz vazia)
#
# Devolve:
#   Uma lista contendo as quatro funções acima.
#
makeCacheMatrix <- function(x = matrix()) {
    
    # 'inv' é a variável que vai guardar a inversa em cache.
    # É inicializada como NULL. Ficará no ambiente da função makeCacheMatrix.
    inv <- NULL
    
    # A função 'set' permite alterar a matriz guardada no objeto.
    # Quando uma nova matriz é definida, a cache 'inv' é limpa (definida como NULL).
    set <- function(y) {
        x <<- y
        inv <<- NULL
    }
    
    # A função 'get' simplesmente devolve a matriz armazenada.
    get <- function() x
    
    # A função 'setinverse' guarda a inversa calculada na cache.
    # Usa o operador <<- para atribuir um valor a 'inv' no ambiente pai (o de makeCacheMatrix).
    setinverse <- function(inverse) inv <<- inverse
    
    # A função 'getinverse' devolve o valor da inversa que está na cache.
    getinverse <- function() inv
    
    # Devolve uma lista com as quatro funções. Damos nomes a cada elemento
    # para que possam ser acedidos com o operador $.
    list(set = set,
         get = get,
         setinverse = setinverse,
         getinverse = getinverse)
}


# -----------------------------------------------------------------------------
# Função 2: cacheSolve
# -----------------------------------------------------------------------------
# Esta função calcula a inversa da "matriz" especial criada por makeCacheMatrix.
# No entanto, primeiro verifica se a inversa já foi calculada.
#
# Argumentos:
#   x: um objeto do tipo "matriz especial" (o resultado de makeCacheMatrix)
#   ...: argumentos adicionais a serem passados para a função solve()
#
# Devolve:
#   A inversa da matriz. Se a cache estiver disponível, devolve o valor
#   da cache, poupando o cálculo.
#
cacheSolve <- function(x, ...) {
    
    # Tenta obter a inversa a partir da cache do objeto 'x'.
    inv <- x$getinverse()
    
    # Se 'inv' não for NULL, significa que temos um valor em cache.
    if (!is.null(inv)) {
        # Imprime uma mensagem a indicar que o cálculo foi evitado.
        message("getting cached data")
        # Devolve o valor da cache.
        return(inv)
    }
    
    # Se 'inv' era NULL, o código continua.
    # Obtém a matriz original a partir do objeto 'x'.
    matriz_original <- x$get()
    
    # Calcula a inversa da matriz usando a função solve().
    inv <- solve(matriz_original, ...)
    
    # Guarda a inversa recém-calculada na cache do objeto 'x'.
    x$setinverse(inv)
    
    # Devolve a inversa.
    inv
}
