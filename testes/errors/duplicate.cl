class Animal {};
class Dog inherits Animal {};
class Cat inherits Animal {};

class Main {
    pet : Animal <- new Dog;

    main() : Object {
        -- ERRO: Dois branches tentando dar match no tipo 'Dog'
        case pet of
            c : Cat => 1;
            d1 : Dog => 2;
            d2 : Dog => 3; 
        esac
    };
};
