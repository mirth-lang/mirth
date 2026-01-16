#!/bin/bash

set -euo pipefail

PathName="$(dirname "$1")"
DirName="$(basename "$PathName")"
BaseName="$(basename "$1")"

make
echo "$DirName" "/" "$BaseName"
case "$DirName" in
    test )
        case "$BaseName" in
            *.mth )
                bash tools/mirth-test.sh -u "$DirName/$BaseName"
                ;;
        esac
        ;;
    examples )
        case "$BaseName" in
            fractal.mth )
                make play-fractal
                ;;
            snake.mth )
                make play-snake
                ;;
            sdl2.mth )
                make play-snake
                ;;
            *.mth )
                ctarget="bin/${BaseName%.*}.c"
                bintarget="bin/${BaseName%.*}"
                makerules="$((cat Makefile | grep "$bintarget" | grep "$ctarget") || echo)"
                if [ -n "$makerules" ] ; then
                    touch bin/docs
                    echo "bin/mirth2 --docs bin/docs --debug \"$DirName/$BaseName\" -o \"$ctarget\""
                    bin/mirth2 --docs bin/docs --debug "$DirName/$BaseName" -o "$ctarget"
                    echo "make \"$bintarget\""
                    make "$bintarget"
                    echo $bintarget
                    "$bintarget"
                else
                    echo "bin/mirth2 -c \"$DirName/$BaseName\""
                    bin/mirth2 -c "$DirName/$BaseName"
                    echo "No rule for \"$bintarget\""
                fi
                ;;
        esac
        ;;
    tools )
        case "$BaseName" in
            build.sh )
                echo "Hi :-)"
                ;;
            make-update.sh )
                bash tools/make-update.sh
                ;;
            mirth-test.sh )
                bash tools/mirth-test.sh -v
                ;;
            build32.bat|build64.bat )
                powershell $1
                diff --strip-trailing-cr bin/mirth3.c bin/wmirth3.c
                ;;
            *.sh )
                bash tools/$BaseName
                ;;
        esac
        ;;
    * )
        case "$BaseName" in
            *.mth )
                bin/mirth2 -c "$1"
                make check-origin-fast
                ;;
        esac
        ;;
esac
