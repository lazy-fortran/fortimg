program test_gif
    !! GIF and BMP files written by another encoder (Pillow) from a picture
    !! of 21 by 19 pixels whose pixel (x, y), counted from 0, has colour
    !! (3x + 5y) mod 6 of red, green, blue, yellow, black and brown: a GIF
    !! plain, interlaced and with colour 0 transparent, and 24-bit and 8-bit
    !! BMPs. A 1-bit BMP is white where x + y is a multiple of 3, else black.
    use iso_fortran_env, only: int8
    use fortimg
    implicit none
    integer, parameter :: W = 21, H = 19
    integer, parameter :: COLS(3, 0:5) = reshape([255, 0, 0, 0, 128, 0, 0, 0, 255, 255, 255, 0, &
        0, 0, 0, 200, 100, 50], [3, 6])
    integer :: failures
    integer(int8), allocatable :: gif(:), gifi(:), gift(:), bmp24(:), bmp8(:), bmp1(:)
    failures = 0
    call fixtures()
    call check_picture(gif, "GIF", .false.)
    call check_picture(gifi, "interlaced GIF", .false.)
    call check_picture(gift, "GIF with transparency", .true.)
    call check_picture(bmp24, "24-bit BMP", .false.)
    call check_picture(bmp8, "8-bit BMP", .false.)
    call check_mono()
    if (failures > 0) error stop "gif and bmp tests failed"
    print '(a)', "gif and bmp: all checks passed"

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

    subroutine check_picture(bytes, what, transparent)
        integer(int8), intent(in) :: bytes(:)
        character(*), intent(in) :: what
        logical, intent(in) :: transparent
        type(image_t) :: img
        integer :: status, x, y, c, bad
        call image_decode(bytes, img, status)
        call check(status == IMG_OK, what // " decodes")
        if (status /= IMG_OK) return
        call check(img%width == W .and. img%height == H, what // " size")
        call image_convert(img, 4)
        bad = 0
        do y = 0, H - 1
            do x = 0, W - 1
                c = mod(3 * x + 5 * y, 6)
                if (transparent .and. c == 0) then
                    if (img%pixels(4, x + 1, y + 1) /= 0_int8) bad = bad + 1
                else
                    if (any(iand(int(img%pixels(1:3, x + 1, y + 1)), 255) /= COLS(:, c)) .or. &
                        img%pixels(4, x + 1, y + 1) /= -1_int8) bad = bad + 1
                end if
            end do
        end do
        call check(bad == 0, what // " pixels")
    end subroutine check_picture

    subroutine check_mono()
        type(image_t) :: img
        integer :: status, x, y, bad, v
        call image_decode(bmp1, img, status)
        call check(status == IMG_OK, "1-bit BMP decodes")
        if (status /= IMG_OK) return
        call image_convert(img, 4)
        bad = 0
        do y = 0, H - 1
            do x = 0, W - 1
                v = merge(255, 0, mod(x + y, 3) == 0)
                if (any(iand(int(img%pixels(1:3, x + 1, y + 1)), 255) /= v)) bad = bad + 1
            end do
        end do
        call check(bad == 0, "1-bit BMP pixels")
    end subroutine check_mono

    function hex(s) result(b)
        character(*), intent(in) :: s
        integer(int8), allocatable :: b(:)
        integer :: k, v
        allocate (b(len(s) / 2))
        do k = 1, size(b)
            read (s(2 * k - 1:2 * k), '(z2)') v
            if (v > 127) v = v - 256
            b(k) = int(v, int8)
        end do
    end function hex

    subroutine fixtures()
        gif = hex( &
            "47494638376115001300820000ffff00008000c86432ff00000000ff0000000000000000002c00000000150013000008" // &
            "59000700104870a0c18208051050c870a1c386100b04904871a2c58a180f6a44b811c0c38f104112b8481263c9001c53" // &
            "761c10b2a5480126639e2cb0b266c197381bcedc5951a5cf832e833e9449f4a2cda33993f25cfab36940003b")
        gifi = hex( &
            "47494638376115001300820000ffff00008000c86432ff00000000ff0000000000000000002c00000000150013004008" // &
            "59000700104870a0c182080b0450c870a1c386100908904871a2c58a18315edca89100c283203f0e80f8b024c9022243" // &
            "aa1cd091a34b02274dca44b9b226c197382bdadc39b367c39c4077a614e8b328d0961285d62c1a536140003b")
        gift = hex( &
            "47494638396115001300820000ffff00008000c86432ff00000000ff00000000000000000021f90401000003002c0000" // &
            "000015001300400859000700104870a0c182080b0450c870a1c386100908904871a2c58a18315edca89100c283203f0e" // &
            "80f8b024c9022243aa1cd091a34b02274dca44b9b226c197382bdadc39b367c39c4077a614e8b328d0961285d62c1a53" // &
            "6140003b")
        bmp24 = hex( &
            "424df604000000000000360000002800000015000000130000000100180000000000c0040000c40e0000c40e00000000" // &
            "0000000000000000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff" // &
            "0000ff00ffff0000ff00ffff0000ff00ffff0000ff000080000000000080000000000080000000000080000000000080" // &
            "0000000000800000000000800000000000800000000000800000000000800000000000800000ff00003264c8ff000032" // &
            "64c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff000032" // &
            "64c8ff00000000ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff" // &
            "00ffff0000ff00ffff0000ff00ffff0000ff00ffff000000000080000000000080000000000080000000000080000000" // &
            "00008000000000008000000000008000000000008000000000008000000000008000000000003264c8ff00003264c8ff" // &
            "00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff" // &
            "00003264c8000000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff" // &
            "0000ff00ffff0000ff00ffff0000ff00ffff0000ff000080000000000080000000000080000000000080000000000080" // &
            "0000000000800000000000800000000000800000000000800000000000800000000000800000ff00003264c8ff000032" // &
            "64c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff000032" // &
            "64c8ff00000000ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff" // &
            "00ffff0000ff00ffff0000ff00ffff0000ff00ffff000000000080000000000080000000000080000000000080000000" // &
            "00008000000000008000000000008000000000008000000000008000000000008000000000003264c8ff00003264c8ff" // &
            "00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff" // &
            "00003264c8000000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff" // &
            "0000ff00ffff0000ff00ffff0000ff00ffff0000ff000080000000000080000000000080000000000080000000000080" // &
            "0000000000800000000000800000000000800000000000800000000000800000000000800000ff00003264c8ff000032" // &
            "64c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff000032" // &
            "64c8ff00000000ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff" // &
            "00ffff0000ff00ffff0000ff00ffff0000ff00ffff000000000080000000000080000000000080000000000080000000" // &
            "00008000000000008000000000008000000000008000000000008000000000008000000000003264c8ff00003264c8ff" // &
            "00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff00003264c8ff" // &
            "00003264c8000000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff0000ff00ffff" // &
            "0000ff00ffff0000ff00ffff0000ff00ffff0000ff00")
        bmp8 = hex( &
            "424d16020000000000004e0000002800000015000000130000000100080000000000c8010000c40e0000c40e00000600" // &
            "00000600000000ffff00008000003264c8000000ff00ff00000000000000030003000300030003000300030003000300" // &
            "030003000000010501050105010501050105010501050105010501000000040204020402040204020402040204020402" // &
            "040204000000000300030003000300030003000300030003000300000000050105010501050105010501050105010501" // &
            "050105000000020402040204020402040204020402040204020402000000030003000300030003000300030003000300" // &
            "030003000000010501050105010501050105010501050105010501000000040204020402040204020402040204020402" // &
            "040204000000000300030003000300030003000300030003000300000000050105010501050105010501050105010501" // &
            "050105000000020402040204020402040204020402040204020402000000030003000300030003000300030003000300" // &
            "030003000000010501050105010501050105010501050105010501000000040204020402040204020402040204020402" // &
            "040204000000000300030003000300030003000300030003000300000000050105010501050105010501050105010501" // &
            "050105000000020402040204020402040204020402040204020402000000030003000300030003000300030003000300" // &
            "030003000000")
        bmp1 = hex( &
            "424d8a000000000000003e00000028000000150000001300000001000100000000004c000000c40e0000c40e00000200" // &
            "00000200000000000000ffffff0092492000492490002492480092492000492490002492480092492000492490002492" // &
            "480092492000492490002492480092492000492490002492480092492000492490002492480092492000")
    end subroutine fixtures

end program test_gif
