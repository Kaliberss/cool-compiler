class Calculadora {
    somar(a : Int, b : Int) : Int {
        a + b
    };
};

class Main {
    calc : Calculadora <- new Calculadora;

    main() : Object {
        -- ERRO: Passando uma String para um parâmetro Int
        calc.somar(10, "Erro Intencional")
    };
};
