/* Puts an icon into a Windows program: icon.exe PROGRAM ICON.ico
   Used for the runtime of SBCL, before the game is added to it. */
#include <windows.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(int argc, char **argv)
{
    static unsigned char ico[1 << 20], group[6 + 14 * 32];
    FILE *file;
    HANDLE update;
    size_t size;
    int number, i;

    if (argc != 3 || !(file = fopen(argv[2], "rb")))
        return fprintf(stderr, "Usage: icon PROGRAM ICON\n"), 1;
    size = fread(ico, 1, sizeof ico, file);
    fclose(file);
    number = ico[4] | ico[5] << 8;
    if (size < 6 || number < 1 || number > 32)
        return fprintf(stderr, "No icon\n"), 1;

    if (!(update = BeginUpdateResourceA(argv[1], FALSE)))
        return fprintf(stderr, "Can't open the program\n"), 1;
    memcpy(group, ico, 6);
    for (i = 0; i < number; i++) {
        /* an entry is the same in both, but its end: position -> number */
        unsigned char *entry = ico + 6 + 16 * i;
        DWORD length, position;
        memcpy(&length, entry + 8, 4);
        memcpy(&position, entry + 12, 4);
        if ((size_t)position + length > size)
            return fprintf(stderr, "Damaged icon\n"), 1;
        memcpy(group + 6 + 14 * i, entry, 12);
        group[6 + 14 * i + 12] = i + 1;
        if (!UpdateResourceA(update, (LPCSTR)RT_ICON, MAKEINTRESOURCEA(i + 1), 1033,
                             ico + position, length))
            return fprintf(stderr, "Can't add an image\n"), 1;
    }
    if (!UpdateResourceA(update, (LPCSTR)RT_GROUP_ICON, MAKEINTRESOURCEA(1), 1033,
                         group, 6 + 14 * number)
        || !EndUpdateResourceA(update, FALSE))
        return fprintf(stderr, "Can't write the program\n"), 1;
    return 0;
}
