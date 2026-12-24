# SPDX-License-Identifier: GPL-3.0-or-later
# Compile the toolbar's one-character XPM palettes to native Cairo ARGB32.
BEGIN {
    rgb["black"] = "000000"; rgb["white"] = "ffffff"
    rgb["gray"] = "bebebe"; rgb["gray40"] = "666666"
    rgb["gray60"] = "999999"; rgb["gray90"] = "e5e5e5"
}
function invalid() {
    print FILENAME ":" FNR ": invalid toolbar XPM" > "/dev/stderr"
    exit 1
}
FNR == 1 {
    if (rows || colors) invalid()
    name = FILENAME
    sub(/^.*\//, "", name)
    sub(/-up\.xpm$/, "", name)
    header = 1
    delete palette
}
FILENAME ~ /-cap-up\.xpm$/ || !/^"/ { next }
{
    split($0, fields, /"/)
    line = fields[2]
    if (header) {
        split(line, size, " ")
        width = size[1]; rows = size[2]; colors = size[3]
        if (size[4] != 1 || width < 1 || rows < 1 || colors < 1) invalid()
        printf "{\"%s\", %d, %d, (uint32_t[]){\n", name, width, rows
        header = 0
    } else if (colors) {
        split(substr(line, 2), spec, " ")
        key = substr(line, 1, 1)
        color = tolower(spec[2])
        if (spec[1] != "c") invalid()
        if (spec[4] == "backgroundToolBarColor") palette[key] = "0"
        else if (color in rgb) palette[key] = "0xff" rgb[color]
        else if (color ~ /^#[0-9a-f]{6}$/) palette[key] = "0xff" substr(color, 2)
        else if (color ~ /^#[0-9a-f]{12}$/)
            palette[key] = "0xff" substr(color, 2, 2) substr(color, 6, 2) substr(color, 10, 2)
        else invalid()
        colors--
    } else {
        if (length(line) != width || !rows) invalid()
        for (i = 1; i <= width; i++) {
            key = substr(line, i, 1)
            if (!(key in palette)) invalid()
            printf "%s,", palette[key]
        }
        print ""
        if (--rows == 0) print "}},"
    }
}
END { if (rows || colors) exit 1 }
