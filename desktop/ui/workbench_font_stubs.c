#include <CoreText/CoreText.h>
#include <caml/mlvalues.h>
#include <math.h>

static Boolean verify_mono(CFStringRef postscript_name) {
    const CGFloat size = 13.0;
    CTFontRef font = CTFontCreateWithName(postscript_name, size, NULL);
    if (font == NULL) {
        return false;
    }
    CFStringRef resolved = CTFontCopyPostScriptName(font);
    CFStringRef family = CTFontCopyFamilyName(font);
    UniChar characters[] = {'i', 'W', '0', ':'};
    CGGlyph glyphs[4];
    CGSize advances[4];
    Boolean matches = resolved != NULL && family != NULL &&
        CFEqual(resolved, postscript_name) && CFEqual(family, CFSTR("IBM Plex Mono")) &&
        CTFontGetGlyphsForCharacters(font, characters, glyphs, 4);
    if (matches) {
        CTFontGetAdvancesForGlyphs(font, kCTFontOrientationHorizontal, glyphs, advances, 4);
        for (int i = 0; i < 4; i++) {
            matches = matches && fabs(advances[i].width - 0.6 * size) < 0.02;
        }
    }
    if (resolved != NULL) CFRelease(resolved);
    if (family != NULL) CFRelease(family);
    CFRelease(font);
    return matches;
}

CAMLprim value caml_ochat_desktop_register_mono(value directory) {
    CFURLRef root = CFURLCreateFromFileSystemRepresentation(kCFAllocatorDefault,
        (const UInt8 *) String_val(directory), caml_string_length(directory), true);
    if (root == NULL) {
        return Val_false;
    }
    CFURLRef fonts = CFURLCreateCopyAppendingPathComponent(kCFAllocatorDefault, root, CFSTR("Fonts"), true);
    CFRelease(root);
    if (fonts == NULL) {
        return Val_false;
    }
    CFURLRef regular = CFURLCreateCopyAppendingPathComponent(kCFAllocatorDefault,
        fonts, CFSTR("IBMPlexMono-Regular.otf"), false);
    CFURLRef medium = CFURLCreateCopyAppendingPathComponent(kCFAllocatorDefault,
        fonts, CFSTR("IBMPlexMono-Medium.otf"), false);
    CFRelease(fonts);
    Boolean registered_regular = regular != NULL &&
        CTFontManagerRegisterFontsForURL(regular, kCTFontManagerScopeProcess, NULL);
    Boolean registered_medium = medium != NULL &&
        CTFontManagerRegisterFontsForURL(medium, kCTFontManagerScopeProcess, NULL);
    Boolean usable = registered_regular && registered_medium &&
        verify_mono(CFSTR("IBMPlexMono")) && verify_mono(CFSTR("IBMPlexMono-Medm"));
    if (!usable && registered_medium) {
        CTFontManagerUnregisterFontsForURL(medium, kCTFontManagerScopeProcess, NULL);
    }
    if (!usable && registered_regular) {
        CTFontManagerUnregisterFontsForURL(regular, kCTFontManagerScopeProcess, NULL);
    }
    if (regular != NULL) CFRelease(regular);
    if (medium != NULL) CFRelease(medium);
    return Val_bool(usable);
}
