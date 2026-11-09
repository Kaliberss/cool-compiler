class Base {
    contador : Int <- "zero"; -- Erro de tipo (Passo 2)
};

class SubClass inherits Base {
    contador : Int <- 10;     -- Shadowing (Passo 1)
    obterTexto() : String { 42 }; -- Erro de retorno (Passo 2)
};
