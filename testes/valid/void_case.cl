class Main inherits IO {
    -- case scrutinee is void; the runtime must abort with "Case on void."
    main() : Object {
        (let x : Object in
            case x of
                s : String => { out_string("string branch\n"); s; };
                i : Int    => { out_int(i); i; };
            esac
        )
    };
};
