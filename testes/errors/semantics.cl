class Helper {
    -- Método auxiliar para o teste de chamada
    somar(a : Int, b : Int) : Int {
        a + b
    };

    -- ERRO SEMÂNTICO 1: Tipo de retorno do método não confere (declarou String, corpo é Int)
    obterTexto() : String {
        123
    };

    -- ERRO SEMÂNTICO 2: Argumento com tipo incompatível (passando String onde esperava Int)
    testarChamada() : Int {
        somar(10, "erro")
    };
};

class Main {
    -- ERRO SEMÂNTICO 3: Inicialização de atributo com tipo incompatível (Int <- String)
    num : Int <- "não é int";

    -- ERRO SEMÂNTICO 4: Condição do 'if' deve ser Bool, mas recebeu Int
    testarIf() : Object {
        if 42 then "ok" else "nok" fi
    };

    -- ERRO SEMÂNTICO 5: Variável não declarada ('variavelInexistente')
    testarVariavel() : Object {
        variavelInexistente + 5
    };

    -- ERRO SEMÂNTICO 6: Comparação de tipos básicos diferentes (Int e String)
    testarIgualdade() : Bool {
        100 = "cem"
    };

    -- ERRO SEMÂNTICO 7: Branches do 'case' com tipos duplicados (Int)
    testarCase(obj : Object) : Int {
        case obj of
            a : Int => 1;
            b : String => 2;
            c : Int => 3;
        esac
    };

    main() : Object {
        new Helper
    };
};
