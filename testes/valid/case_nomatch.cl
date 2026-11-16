class Main inherits IO {
    -- case with no matching branch on a NON-void object: abort reports the
    -- scrutinee's dynamic class name (kept cool-comp behavior).
    main() : Object {
        case 5 of
            s : String => { out_string("string branch\n"); s; };
            b : Bool   => { out_string("bool branch\n"); b; };
        esac
    };
};
