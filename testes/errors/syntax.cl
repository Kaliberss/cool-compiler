class Main {
    -- ERRO SINTÁTICO 1: Falta o tipo do atributo (ex: Int) após os dois pontos
    valor : <- 10;

    -- ERRO SINTÁTICO 2: Parêntese aberto nunca é fechado
    calcular() : Int {
        (5 + 10
    };

    -- Isso será analisado corretamente graças à sua estratégia de recuperação!
    main() : Object {
        new Object
    };
};
