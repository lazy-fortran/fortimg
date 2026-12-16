program test_metafile
    !! Metafiles built here: an EMF of 100 by 50 device units with a red
    !! brush filling a rectangle over its left half, and a placeable WMF of
    !! 200 by 200 logical units with a blue ellipse in its middle. The decoded
    !! pixels show the shapes in their colours and the rest transparent.
    use iso_fortran_env, only: int8
    use fortimg
    implicit none
    integer :: failures
    failures = 0
    call check_emf()
    call check_wmf()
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

    integer function px(img, x, y, c)
        type(image_t), intent(in) :: img
        integer, intent(in) :: x, y, c
        px = iand(int(img%pixels(c, x, y)), 255)
    end function px

end program test_metafile
