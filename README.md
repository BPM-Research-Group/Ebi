# Ebi - a process mining tool

Ebi is a process mining software suite, maintained by the [BPM group](https://leemans.ch/group) of the RWTH Aachen University, Germany. 
It contains several algorithms and techniques that perform analyses on event logs and process models.

Ebi can be used in several manners:
1. Directly in a [browser](#use-ebi-from-a-browser),
1. as a [command-line utility](#use-ebi-as-a-command-line-utility),
1. in the [ProM](#use-ebi-in-prom) framework,
1. in the [Knime](#use-ebi-in-the-knime-analytics-platform) analytics platform,
1. from [Rust](#call-ebi-from-rust),
1. from [Python](#call-ebi-from-python),
1. from [Java](#call-ebi-from-java) and 
1. from [Javascript](#call-ebi-from-javascript). 

Ebi provides process mining and stochastic process mining algorithms, and supports exact arithmetic for most of these algorithms.

More information on its use can be found in its [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).

# Using Ebi

## Use Ebi from a browser

Most commands of Ebi can be used directly from the browser on the [commands page](https://bpm-research-group.github.io/Ebi/commands.html).

This will run fully on your computer, is limited to 4GB of RAM and single-threaded.
Ebi does not upload or store files; everything is ran locally on your computer or smart device.

## Use Ebi as a command line utility

1. Download Ebi CLI for [Windows](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/Ebi-x86_64-windows.exe), for [Linux](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/Ebi-x86_64-linux) or for [Mac](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/Ebi-arm-apple).
    Older versions are available [here](https://github.com/BPM-Research-Group/Ebi/releases/).
1. In Linux or on a Mac, give the file execution permissions:

    `sudo chmod +x [ebi executable]`

    On Windows, this step is not necessary.

1. Open a command prompt and run the executable.
    Installation is not necessary, and Ebi does not require internet access.
1. For an overview of the commands, refer to the [commands page](https://bpm-research-group.github.io/Ebi/commands.html) or the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).

Ebi runs on many other platforms by self-compilation; please see the [development](#feedback--development) section.

A good way to get started is to try `ebi info` followed by the name of a file, which will parse the file and print some information about it.

## Use Ebi in ProM

Ebi is also available in the [ProM framework](https://promtools.org) on Windows and Linux.
In the ProM Package Manager, install Ebi. 
Then, several Ebi commands can be used like any other ProM plug-in. 
As Ebi is extremely flexible in its inputs and outputs, please ensure you choose the correct input and output plug-in (there are many). 

The [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf) indicates which commands are available in ProM.

## Use Ebi in the Knime analytics platform

Ebi is available in the Knime analytics platform on Windows and Linux.
For instructions to install and use it, please refer to [here](https://github.com/humam-kourani/ebi-for-knime#installing-the-extension).

# Call Ebi from other software

## Call Ebi from Python

Ebi can be used as a Python package, which integrates with [PM4Py](https://pypi.org/project/pm4py/).

1. Install the Ebi-pm package using pip: 

        pip install ebi-pm
        pip install pm4py

1. Then, one can use Ebi as follows:

        import pm4py
        import ebi
        # Load a log using PM4Py
        log = pm4py.read_xes("myLog.xes", return_legacy_log_object=True)
        # Load a model as a string
        with open('mymodel.slpn', 'r') as file:
            model = file.read()
        # Call the Ebi function
        result = ebi.conformance_earth_movers_sample(
            log,
            model,
            1000
        )
        print(result)

The names of the Ebi functions can be found on the [commands page](https://bpm-research-group.github.io/Ebi/commands.html) or in the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).

Some PM4Py objects, such as event logs, are read directly by Ebi, but most are passed as strings.
If Ebi returns an exact fraction, it is returned as an `ebi.EbiFraction`, which is a Python `fractions.Fraction` from the standard library.
`ebi.Fraction` was introduced in 0.3.41 and includes support for indexing results as the array `[approximation, numerator, denominator]`. This array format is also deprecated from 0.3.41.


## Call Ebi from Rust

Ebi can be used as a Rust crate, available from [crates.io](https://crates.io/crates/ebi).

1. Add the following to the Cargo.toml file:

        [dependencies]
        ebi = "*"

1. Then, one can use Ebi as follows:

        use ebi::ebi_objects::FiniteStochasticLanguage;
        use ebi::{
            ebi_traits::ebi_trait_finite_stochastic_language::EbiTraitFiniteStochasticLanguage,
            techniques::earth_movers_stochastic_conformance::EarthMoversStochasticConformance,
        };
        use ebi_objects::ebi_arithmetic::{Fraction, One};
        use std::fs;

        // Read the first file, box it and cast it as a trait
        let fin1 = fs::read_to_string("testfiles/empty_trace.slang").unwrap();
        let mut slang1 = fin1.parse::<FiniteStochasticLanguage>().unwrap();

        // Read the second file, box it and cast it as a trait
        let fin2 = fs::read_to_string("testfiles/empty_trace.slang").unwrap();
        let mut slang2 = fin2.parse::<FiniteStochasticLanguage>().unwrap();

        // Compute EMSC
        let emsc = slang1
            .earth_movers_stochastic_conformance(slang2.as_mut())
            .unwrap();
        assert_eq!(emsc, Fraction::one());

## Call Ebi from Java

To use Ebi from Java:
1.  Download the Ebi [Java library](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/Ebi.jar) and add it to the Class Path of your program.

1.  Then, one can use Ebi as follows:
        
        import org.ebitools.Ebi;
        import java.nio.file.Files;
        import java.nio.charset.StandardCharsets;

        //Load the inputs as strings.
        String log = Files.readString("log.xes", StandardCharsets.UTF_8);

        //Call Ebi through a generic function.
        //The first argument is the full name of the Ebi command, 
        // the second is the desired output format, 
        // and the third is an array of command parameters in string format.
        String result = Ebi.callEbi("Ebi analyse completeness", ".frac", new String[] {log});

        //Call Ebi through a command-specific function.
        //The first argument is the desired output format, the remaining arguments are the command's inputs.
        String info = Ebi.information(".txt", log);

The [commands](https://bpm-research-group.github.io/Ebi/commands.html) page indicates the commands that can be called from Java.

## Call Ebi from Javascript

Ebi is available as an [NPM library](https://www.npmjs.com/package/ebi_pm).

# Feedback & Development

Got a feature request? Found a bug? 
Please use our [Github issue page](https://github.com/BPM-Research-Group/Ebi/issues).

Ebi is hosted on [Github](https://github.com/BPM-Research-Group/Ebi).
To get started with development, or to compile Ebi yourself:

1. Install [Rustup](https://www.rust-lang.org/tools/install)
1. Log out and in again
1. Install Visual Studio Code
1. In Visual Studio Code, install the extension [rust-analyzer](https://code.visualstudio.com/docs/languages/rust)
1. With a browser, go to the project on [Github](https://github.com/BPM-Research-Group/Ebi), choose "Clone", "Visual Studio Code (SSH)", and clone it in Visual Studio Code.
1. To run Ebi, use the terminal of Visual Studio Code to give the command "cargo run --" instead of "ebi". Everything else is equivalent to the commands mentioned in the manual.
1. To compile Ebi, give the command "cargo build --release". The binary is then placed in the project folder, in the "build/release" sub-folder.

Information on the architecture of Ebi, including its sub-crates, can be found in the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf) and in the [code documentation](https://docs.rs/ebi/latest/).

## Pull requests
We welcome pull requests on [Github](https://github.com/BPM-Research-Group/Ebi).
Before submitting a pull request:

1. Run `cargo clippy` and address new lints if they are sensible.
1. Check that Ebi compiles with all feature flags using `src/tests/compile_all.sh`.
1. Test Ebi locally using two steps. The first is `src/tests/test.sh`. On Windows, rename this file to .bat and remove the first 7 lines. This script is targeted to be replaced by `cargo xtask test`
1. The second stage, `cargo xtask test` runs the Rust and Python tests. It does not yet cover Java or JavaScript. Run `cargo xtask python env rebuild` once first.

## Exact arithmetic

To avoid the numeric instability of floats, Ebi uses exact arithmetic computations whenever possible.

There are several exact number types available: 
please use [Fraction](https://docs.rs/ebi_arithmetic/latest/ebi_arithmetic/type.Fraction.html) whenever possible, use [LogPolynomial](https://docs.rs/ebi_arithmetic/latest/ebi_arithmetic/type.LogPolynomial.html) if there are logarithms involved, and use [Real](https://docs.rs/ebi_arithmetic/latest/ebi_arithmetic/type.Real.html) only if there are square roots involved.

By default, Ebi uses exact arithmetic.
Commands can opt out by setting the `exact_arithmetic` flag to `false`.
Users can also opt out by providing the `--approximate` flag on the command-line interface, or by compiling with the feature `approximatearithmetic`.

Please note that exact and approximate (double precision) arithmetic cannot be combined, thus functions should set this function as early as possible.

## License

Ebi has a dual MIT and GPL license.

