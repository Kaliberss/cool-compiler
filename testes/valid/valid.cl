class Animal {
    name : String <- "Bicho";
    
    speak() : String {
        "???"
    };
};

class Dog inherits Animal {
    speak() : String {
        "Woof!"
    };
};

class Main {
    main() : Object {
        let a : Animal <- new Dog,
            x : Int <- 5,
            y : Int <- 10
        in {
            -- Verifica Dispatch, Let, Loop e LCA tudo de uma vez
            while x < y loop {
                a.speak();
                x <- x + 1;
            } pool;
        }
    };
};
