# zenxr/scadclj-socketholders

Toying with clj-scad by generating some socket holders for the ratchets in my toolbox.

![Example models](resources/docs/examples.png)

## Dependencies

- Clojure [install instructions](https://clojure.org/guides/install_clojure)
- OpenSCAD [install instructions](https://openscad.org/downloads.html)
    - Its probably available your package manager
    - Only if you'd like to render the generated `.scad`

## Usage

I barely know what I'm doing!

Edit the model with your parameters, following documentation in code comments.  
This will generate `out.scad` in CWD.

    $ clojure -X:run

That said, I really only use this via REPL + editor integration.
