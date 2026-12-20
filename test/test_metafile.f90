program test_metafile
    !! Metafiles built here: an EMF of 100 by 50 device units with a red
    !! brush filling a rectangle over its left half, and a placeable WMF of
    !! 200 by 200 logical units with a blue ellipse in its middle. The decoded
    !! pixels show the shapes in their colours and the rest transparent.
    !! Text goes to a glyph renderer that draws every character as a block
    !! of its height and records the text it was given.
    use iso_fortran_env, only: int8
    use fortimg
    implicit none
    integer :: failures
    character(len=64) :: seen = "", seen_face = ""
    failures = 0
    call check_emf()
    call check_wmf()
    call metafile_set_text(blocks)
    call check_wmf_text()
    call check_emf_text()
    if (failures > 0) error stop "metafile tests failed"
    print '(a)', "metafile: all checks passed"

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

    function le(v, n) result(b)
        !! v as n little-endian bytes.
        integer, intent(in) :: v, n
        integer(int8), allocatable :: b(:)
        integer :: k
        allocate (b(n))
        do k = 1, n
            b(k) = int(iand(ishft(v, -8 * (k - 1)), 255), int8)
            if (iand(ishft(v, -8 * (k - 1)), 255) > 127) &
                b(k) = int(iand(ishft(v, -8 * (k - 1)), 255) - 256, int8)
        end do
    end function le

    function rec(kind, body) result(b)
        !! An EMF record: type, size, body.
        integer, intent(in) :: kind
        integer(int8), intent(in) :: body(:)
        integer(int8), allocatable :: b(:)
        b = [le(kind, 4), le(8 + size(body), 4), body]
    end function rec

    subroutine check_emf()
        integer(int8), allocatable :: f(:), header(:)
        type(image_t) :: img
        integer :: status
        ! header: bounds 0 0 99 49, frame, signature " EMF", version, size,
        ! records, handles, reserved, description, palette, device, millimeters
        header = [le(0, 4), le(0, 4), le(99, 4), le(49, 4), le(0, 4), le(0, 4), le(2646, 4), &
            le(1323, 4), le(int(z'464D4520'), 4), le(int(z'00010000'), 4), le(0, 4), le(0, 4), &
            le(2, 2), le(0, 2), le(0, 4), le(0, 4), le(0, 4), le(1920, 4), le(1080, 4), le(508, 4), &
            le(286, 4)]
        f = [rec(1, header), &
            rec(39, [le(1, 4), le(0, 4), le(int(z'0000FF'), 4), le(0, 4)]), &   ! brush 1: red, BS_SOLID
            rec(37, [le(1, 4)]), &                                             ! select it
            rec(37, [le(int(z'80000008'), 4)]), &                              ! NULL_PEN
            rec(43, [le(0, 4), le(0, 4), le(50, 4), le(50, 4)]), &             ! rectangle
            rec(14, [le(0, 4), le(0, 4), le(20, 4)])]
        call check(is_emf(f), "an EMF by its signature")
        call metafile_decode(f, img, status, max_side=100)
        call check(status == IMG_OK, "the EMF decodes")
        if (status /= IMG_OK) return
        call check(img%width == 100 .and. img%height == 50, "EMF size from its bounds")
        call check(px(img, 20, 25, 1) == 255 .and. px(img, 20, 25, 3) == 0 .and. px(img, 20, 25, 4) == 255, &
            "the rectangle is red")
        call check(px(img, 80, 25, 4) == 0, "outside the rectangle is transparent")
        ! a window extent in the default mapping mode (MM_TEXT) changes nothing
        f = [rec(1, header), rec(9, [le(1000, 4), le(1000, 4)]), &
            rec(39, [le(1, 4), le(0, 4), le(int(z'0000FF'), 4), le(0, 4)]), rec(37, [le(1, 4)]), &
            rec(37, [le(int(z'80000008'), 4)]), rec(43, [le(0, 4), le(0, 4), le(50, 4), le(50, 4)]), &
            rec(14, [le(0, 4), le(0, 4), le(20, 4)])]
        call metafile_decode(f, img, status, max_side=100)
        call check(status == IMG_OK, "an EMF with a window extent decodes")
        if (status /= IMG_OK) return
        call check(px(img, 20, 25, 1) == 255 .and. px(img, 20, 25, 4) == 255 .and. px(img, 80, 25, 4) == 0, &
            "a window extent counts only in the scaling mapping modes")
    end subroutine check_emf

    subroutine check_wmf()
        integer(int8), allocatable :: f(:)
        type(image_t) :: img
        integer :: status
        ! placeable header: key, handle, bounds 0 0 200 200, inch, reserved, checksum
        f = [le(int(z'9AC6CDD7'), 4), le(0, 2), le(0, 2), le(0, 2), le(200, 2), le(200, 2), &
            le(1440, 2), le(0, 4), le(0, 2), &
        ! META_HEADER: type 1, 9 words, version, size, objects, max record, params
            le(1, 2), le(9, 2), le(int(z'0300'), 2), le(0, 4), le(2, 2), le(0, 4), le(0, 2), &
        ! CREATEBRUSHINDIRECT solid blue, SELECTOBJECT 0
            le(7, 4), le(int(z'02FC'), 2), le(0, 2), le(int(z'FF0000'), 4), le(0, 2), &
            le(4, 4), le(int(z'012D'), 2), le(0, 2), &
        ! ELLIPSE bottom 150 right 150 top 50 left 50
            le(7, 4), le(int(z'0418'), 2), le(150, 2), le(150, 2), le(50, 2), le(50, 2), &
            le(3, 4), le(0, 2)]
        call check(is_wmf(f), "a WMF by its placeable header")
        call metafile_decode(f, img, status, max_side=200)
        call check(status == IMG_OK, "the WMF decodes")
        if (status /= IMG_OK) return
        call check(img%width == 200 .and. img%height == 200, "WMF size from its bounds")
        call check(px(img, 100, 100, 3) == 255 .and. px(img, 100, 100, 1) == 0, "the ellipse is blue")
        call check(px(img, 55, 55, 4) == 0, "the corner outside the ellipse is transparent")
    end subroutine check_wmf

    subroutine blocks(face, height, weight, italic, text, cov, left, top, advance, ascent)
        character(*), intent(in) :: face, text
        real, intent(in) :: height
        integer, intent(in) :: weight
        logical, intent(in) :: italic
        real, allocatable, intent(out) :: cov(:, :)
        integer, intent(out) :: left, top
        real, intent(out) :: advance, ascent
        integer :: n
        if (len(text) > 1 .or. len_trim(seen) == 0) seen = text
        seen_face = face
        n = nint(abs(height))
        allocate (cov(n / 2 * max(1, len(text)), n))
        cov = 1.0
        left = 0
        top = n
        advance = real(size(cov, 1))
        ascent = real(n)
        if (weight < 0 .or. italic) cov = 0.0
    end subroutine blocks

    subroutine check_wmf_text()
        !! Green "Hi" of a 20-unit font at the baseline point (50, 100), then
        !! the Symbol font's "a", which is alpha.
        integer(int8), allocatable :: f(:)
        type(image_t) :: img
        integer :: status
        f = [le(int(z'9AC6CDD7'), 4), le(0, 2), le(0, 2), le(0, 2), le(200, 2), le(200, 2), &
            le(1440, 2), le(0, 4), le(0, 2), &
            le(1, 2), le(9, 2), le(int(z'0300'), 2), le(0, 4), le(2, 2), le(0, 4), le(0, 2), &
        ! CREATEFONTINDIRECT height -20, weight 400, face "Arial"; SELECTOBJECT 0
            le(20, 4), le(int(z'02FB'), 2), le(-20, 2), le(0, 2), le(0, 2), le(0, 2), le(400, 2), &
            le(0, 4), le(0, 4), transfer("Arial" // repeat(achar(0), 11), [0_int8]), &
            le(4, 4), le(int(z'012D'), 2), le(0, 2), &
        ! SETTEXTCOLOR green, SETTEXTALIGN baseline, TEXTOUT "Hi" at y 100, x 50
            le(5, 4), le(int(z'0209'), 2), le(int(z'00FF00'), 4), &
            le(4, 4), le(int(z'012E'), 2), le(24, 2), &
            le(7, 4), le(int(z'0521'), 2), le(2, 2), transfer("Hi", [0_int8]), le(100, 2), le(50, 2), &
            le(3, 4), le(0, 2)]
        call metafile_decode(f, img, status, max_side=200)
        call check(status == IMG_OK, "the WMF with text decodes")
        if (status /= IMG_OK) return
        call check(trim(seen) == "Hi" .and. trim(seen_face) == "Arial", "the text and its font reach the renderer")
        call check(px(img, 55, 95, 2) == 255 .and. px(img, 55, 95, 4) == 255, "the text is green above the baseline")
        call check(px(img, 55, 105, 4) == 0, "nothing below the baseline")
        call check(px(img, 45, 95, 4) == 0, "nothing left of the reference point")
        seen = ""
        f(60) = 2_int8                                   ! charset SYMBOL_CHARSET
        f(size(f) - 11) = int(iachar("a"), int8)
        f(size(f) - 10) = int(iachar("b"), int8)
        call metafile_decode(f, img, status, max_side=200)
        call check(trim(seen) == achar(206) // achar(177) // achar(206) // achar(178), "Symbol's a and b are alpha and beta")
        seen = ""
        f(60) = 0_int8                                   ! ANSI_CHARSET, face Symbol
        f(65:71) = transfer("Symbol" // achar(0), [0_int8])
        call metafile_decode(f, img, status, max_side=200)
        call check(trim(seen) == achar(206) // achar(177) // achar(206) // achar(178), &
            "the Symbol face's a and b are alpha and beta")
        ! MT Extra, MathType's symbols, with the symbol character set: h is
        ! h bar (U+210F), l is script l (U+2113)
        seen = ""
        f(60) = 2_int8
        f(65:73) = transfer("MT Extra" // achar(0), [0_int8])
        f(size(f) - 11) = int(iachar("h"), int8)
        f(size(f) - 10) = int(iachar("l"), int8)
        call metafile_decode(f, img, status, max_side=200)
        call check(trim(seen) == achar(226) // achar(132) // achar(143) // achar(226) // achar(132) // achar(147), &
            "MT Extra's h and l are h bar and script l")
        ! escapement 900: the text runs upwards from the reference point,
        ! its glyphs left of the line through it
        f(60) = 0_int8
        f(51:52) = le(900, 2)
        call metafile_decode(f, img, status, max_side=200)
        call check(px(img, 45, 90, 4) == 255 .and. px(img, 55, 95, 4) == 0, "text turned by its escapement")
    end subroutine check_wmf_text

    subroutine check_emf_text()
        !! "AB" in UTF-16 at (10, 30), aligned at the top, with advances of 20
        !! units each, so that B starts at 30.
        integer(int8), allocatable :: f(:), header(:), logfont(:), text(:)
        type(image_t) :: img
        integer :: status
        header = [le(0, 4), le(0, 4), le(99, 4), le(49, 4), le(0, 4), le(0, 4), le(2646, 4), &
            le(1323, 4), le(int(z'464D4520'), 4), le(int(z'00010000'), 4), le(0, 4), le(0, 4), &
            le(2, 2), le(0, 2), le(0, 4), le(0, 4), le(0, 4), le(1920, 4), le(1080, 4), le(508, 4), &
            le(286, 4)]
        logfont = [le(-10, 4), le(0, 4), le(0, 4), le(0, 4), le(400, 4), le(0, 4), le(0, 4), &
            le(iachar("X"), 2), le(0, 62)]
        ! bounds, mode, scales, then EMRTEXT: point, count, string at 76,
        ! options, rectangle, advances at 80
        text = [le(0, 16), le(1, 4), le(0, 4), le(0, 4), le(10, 4), le(30, 4), le(2, 4), le(76, 4), &
            le(0, 4), le(0, 16), le(80, 4), le(iachar("A"), 2), le(iachar("B"), 2), le(20, 4), le(20, 4)]
        f = [rec(1, header), rec(82, [le(1, 4), logfont]), rec(37, [le(1, 4)]), &
            rec(24, [le(int(z'0000FF'), 4)]), rec(84, text), rec(14, [le(0, 4), le(0, 4), le(20, 4)])]
        seen = ""
        call metafile_decode(f, img, status, max_side=100)
        call check(status == IMG_OK, "the EMF with text decodes")
        if (status /= IMG_OK) return
        call check(trim(seen) == "AB" .and. trim(seen_face) == "X", "the EMF's wide text and font")
        call check(px(img, 13, 33, 1) == 255 .and. px(img, 13, 33, 4) == 255, "A below its top reference point")
        call check(px(img, 33, 33, 1) == 255, "B at its advance")
        call check(px(img, 25, 33, 4) == 0, "the gap between the advances stays empty")
    end subroutine check_emf_text

    integer function px(img, x, y, c)
        type(image_t), intent(in) :: img
        integer, intent(in) :: x, y, c
        px = iand(int(img%pixels(c, x, y)), 255)
    end function px

end program test_metafile
