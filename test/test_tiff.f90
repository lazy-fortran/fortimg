program test_tiff
    !! TIFF files that Pillow wrote of a 4 by 2 RGB image (red, green, blue,
    !! white; three greys and black), compressed with LZW, PackBits and
    !! Deflate: each decodes to the same pixels, opaque.
    use iso_fortran_env, only: int8
    use fortimg
    implicit none
    integer :: failures
    integer, parameter :: LZW(164) = [ &
        73, 73, 42, 0, 32, 0, 0, 0, 128, 63, 192, 16, 56, 20, 17, 255, 7, 5, 5, 3, 194, 129, 144, &
        240, 140, 80, 45, 64, 192, 16, 16, 0, 10, 0, 0, 1, 3, 0, 1, 0, 0, 0, 4, 0, 0, 0, 1, 1, 3, &
        0, 1, 0, 0, 0, 2, 0, 0, 0, 2, 1, 3, 0, 3, 0, 0, 0, 158, 0, 0, 0, 3, 1, 3, 0, 1, 0, 0, 0, &
        5, 0, 0, 0, 6, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, 17, 1, 4, 0, 1, 0, 0, 0, 8, 0, 0, 0, 21, &
        1, 3, 0, 1, 0, 0, 0, 3, 0, 0, 0, 22, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, 23, 1, 4, 0, 1, 0, &
        0, 0, 23, 0, 0, 0, 28, 1, 3, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 8, 0, 8, 0, 8, 0]
    integer, parameter :: PACKBITS(162) = [ &
        73, 73, 42, 0, 30, 0, 0, 0, 0, 255, 254, 0, 0, 255, 254, 0, 253, 255, 8, 10, 20, 30, 40, &
        50, 60, 70, 80, 90, 254, 0, 10, 0, 0, 1, 3, 0, 1, 0, 0, 0, 4, 0, 0, 0, 1, 1, 3, 0, 1, 0, &
        0, 0, 2, 0, 0, 0, 2, 1, 3, 0, 3, 0, 0, 0, 156, 0, 0, 0, 3, 1, 3, 0, 1, 0, 0, 0, 5, 128, &
        0, 0, 6, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, 17, 1, 4, 0, 1, 0, 0, 0, 8, 0, 0, 0, 21, 1, 3, &
        0, 1, 0, 0, 0, 3, 0, 0, 0, 22, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, 23, 1, 4, 0, 1, 0, 0, 0, &
        22, 0, 0, 0, 28, 1, 3, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 8, 0, 8, 0, 8, 0]
    integer, parameter :: DEFLATE(170) = [ &
        73, 73, 42, 0, 38, 0, 0, 0, 120, 156, 251, 207, 192, 192, 240, 31, 132, 255, 255, 255, &
        207, 37, 34, 167, 97, 100, 227, 22, 16, 197, 192, 192, 0, 0, 113, 106, 7, 189, 10, 0, 0, &
        1, 3, 0, 1, 0, 0, 0, 4, 0, 0, 0, 1, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, 2, 1, 3, 0, 3, 0, 0, &
        0, 164, 0, 0, 0, 3, 1, 3, 0, 1, 0, 0, 0, 8, 0, 0, 0, 6, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, &
        17, 1, 4, 0, 1, 0, 0, 0, 8, 0, 0, 0, 21, 1, 3, 0, 1, 0, 0, 0, 3, 0, 0, 0, 22, 1, 3, 0, 1, &
        0, 0, 0, 2, 0, 0, 0, 23, 1, 4, 0, 1, 0, 0, 0, 30, 0, 0, 0, 28, 1, 3, 0, 1, 0, 0, 0, 1, 0, &
        0, 0, 0, 0, 0, 0, 8, 0, 8, 0, 8, 0]
    integer, parameter :: EXPECT(3, 8) = reshape([255, 0, 0, 0, 255, 0, 0, 0, 255, 255, 255, 255, &
        10, 20, 30, 40, 50, 60, 70, 80, 90, 0, 0, 0], [3, 8])
    failures = 0
    call check_file("LZW", LZW)
    call check_file("PackBits", PACKBITS)
    call check_file("Deflate", DEFLATE)
    if (failures > 0) error stop "tiff tests failed"
    print '(a)', "tiff: all checks passed"

contains

    subroutine check_file(name, data)
        character(*), intent(in) :: name
        integer, intent(in) :: data(:)
        integer(int8), allocatable :: b(:)
        type(image_t) :: img
        integer :: status, k, x, y
        logical :: same
        allocate (b(size(data)))
        do k = 1, size(data)
            b(k) = int(data(k) - merge(256, 0, data(k) > 127), int8)
        end do
        call check(is_tiff(b), name // ": a TIFF by its header")
        call image_decode(b, img, status)
        call check(status == IMG_OK .and. img%width == 4 .and. img%height == 2, name // ": decodes 4 by 2")
        if (status /= IMG_OK) return
        same = .true.
        do k = 1, 8
            x = mod(k - 1, 4) + 1
            y = (k - 1) / 4 + 1
            same = same .and. all(iand(int(img%pixels(1:3, x, y)), 255) == EXPECT(:, k)) .and. &
                iand(int(img%pixels(4, x, y)), 255) == 255
        end do
        call check(same, name // ": the pixels")
    end subroutine check_file

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

end program test_tiff
