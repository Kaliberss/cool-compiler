class Main inherits IO {
    -- Equality with void operands: void = void is true; void compared to
    -- any object is false. No operand is ever dereferenced. (Lets of
    -- Int/Bool/String default to prototypes, not void; only class types
    -- default to void.)
    main() : Object {
        {
            (let x : Object in
                if x = x then out_string("eq\n") else out_string("ne? got ne\n") fi);
            (let x : Object in (let y : Object in
                if x = y then out_string("eq\n") else out_string("ne? got ne\n") fi));
            (let x : Object <- new Object in
                if x = new Object then out_string("ne? got eq\n") else out_string("ne\n") fi);
            (let x : Object in (let y : Object <- new Object in
                if x = y then out_string("ne? got eq\n") else out_string("ne\n") fi));
            if 5 = 5 then out_string("eq\n") else out_string("ne? got ne\n") fi;
            if "a" = "a" then out_string("eq\n") else out_string("ne? got ne\n") fi;
            0;
        }
    };
};
