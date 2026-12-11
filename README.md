# m3f ![Continuous Integration](https://github.com/bokesan/m3f/actions/workflows/ci.yml/badge.svg)

List or modify metadata of Hasselblad raw files.

*Note:* since version 13.68 from 2026-12-10, ExifTool has write support for 3FR files. Because 
of this, `m3f` is unlikely to see further development, as the missing write support in ExifTool
was the main reason to start this project. 

## Install / Build

The installation consists of a single executable, `m3f`. Download the version for your
OS from releases and unzip it in a folder in your path.

Building from source requires a Common Lisp implementation. `m3f` is tested with and
known to work with [SBCL](https://www.sbcl.org/) and
[CCL](https://ccl.clozure.com/),
but should also work with other implementations.

## Usage

`m3f` is a command-line application. By default, it displays the
metadata in a format as close as possible to what the "Capture Info"
tab in Phocus shows. For example:

```
$ m3f test/resources/raw1.3FR
        Device: CFV 100C/907X, firmware 3.2.0
       Created: 2025:01:16 15:46:52
    Dimensions: 8742x11656, crop mode 65:24 (XPan): 4302x11656
          Lens: XCD 28P, serial number: 8QHI15094 (year: 2024)
     Converter:
     Extension: 9 mm
           HTS: ?
           ISO: 400
       Shutter: 1/160
      Aperture: f/4.0
   Light Meter: Centre W
 Exposure Mode: Aperture
    Focus Mode: Single
 Serial Number: JT63001117
GPS Coordinate: ?
   Orientation: Rotate 90 CW
       Quality: 16 bit
 White Balance: Daylight
    Drive Mode: Single Shot
```

The lines up to and including "GPS Coordinate" should be identical to
the information shown by Phocus, except that `m3f` will sometimes
display more details, such as the lens serial number.

A "?" means that I have not yet been able to decode the information.
I need help with that; see [the wiki](https://github.com/bokesan/m3f/wiki).

Running `m3f` without arguments will display detailed usage
information.

### Writing lens information into 3FR files

`m3f` can also write lens metadata into 3FR files, for example for
photos taken using dumb adapters or using a digital back on
a technical camera.
Files taken with a native lens are never modified.

Setting the focal length and aperture:

    $ m3f --focallength=135 --fnumber=5.6 B0001234.3FR

You can also set the lens name and serial number.
To use this feature, you need to prepare
a configuration file with your lens data. The format is quite simple.
Each lens starts with the line "[lens]" followed by the lens information.
Empty lines and lines having "#" as the first non-whitespace character
are skipped. The order of fields within a lens entry does not matter.
The fields `name` and `tag` are required, all others are optional.
Here is an example:

```
[lens]
name = My Prime Lens 1.4/400
make = Wonder Co.
focal length = 400
max aperture = 1.4
serial number = 12345AA
tag = fast400, theWonder

[lens]
tag = 12-800
name = Tiny Zoom 12-800 f13-22
make = Tiny Lenses Inc.
max aperture = 13 - 22
focal length = 12 - 800
serial number = abcde123
```

Name the file `m3f.conf` and put it into your user configuration directory,
typically `$HOME/.config` on Linux and macOS, and `%APPDATA%` /
`\Users\<Name>\AppData\Roaming` on Windows.
You can also use multiple files by creating a subdirectory `m3f` in
the configuration directory. `m3f` will read all files with one of the extensions
`.conf` or `.txt` in that subdirectory.

Setting the lens and aperture:

    $ m3f --lens=thewonder --fnumber=6.7 B0002345.3FR

The name you use with the `--lens` option is matched against the names you
gave in the `tag` field of that lens. Matching ignores case.

If a different lens has already been set in a file, `m3f` will not change
the file unless you use `--force`. In that case, all lens fields
are replaced, including the focal length.

For prime lenses, the focal length from the lens data will be used, so
you don't need to specify it. For zoom lenses, include the focal length:

    $ m3f --lens=12-800 --fnumber=29 --focallength=50 B0003456.3FR
