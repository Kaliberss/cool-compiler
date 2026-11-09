class Animal {
    idade : Int <- 0;
    
    getIdade() : Int {
        idade
    };
};

class Dog inherits Animal {
    -- ERRO: Tentando redefinir um atributo herdado!
    idade : Int <- 5; 
    
    raca : String <- "Husky";
};

class Main {
    main() : Object {
        new Dog
    };
};
