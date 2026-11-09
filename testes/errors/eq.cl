class Animal {};
class Dog inherits Animal {};

class Main {
    meuCachorro : Dog <- new Dog;
    meuAnimal : Animal <- new Animal;

    main() : Object {
        {
            -- ISSO É VÁLIDO: Comparando objetos normais
            if meuCachorro = meuAnimal then 1 else 0 fi;
            
            -- ERRO: Comparando um Int básico com uma String básica
            if 5 = "Cinco" then 1 else 0 fi;
        }
    };
};
