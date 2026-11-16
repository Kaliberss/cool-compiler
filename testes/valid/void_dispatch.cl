class Main inherits IO {
    -- x is initialized to void (no init expression); dispatching on it
    -- must abort cleanly instead of segfaulting.
    main() : Object {
        (let x : IO in
            {
                x.out_string("never printed\n");
                0;
            }
        )
    };
};
