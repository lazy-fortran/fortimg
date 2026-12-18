program test_gif_encode
    !! GIFs written by gif_encode and read back by gif_decode: few colours
    !! exactly, transparency, a gradient of 4096 colours within the error of
    !! 5-bit median cut, noise long enough to fill the code table, and the
    !! first frame of an animation.
    use iso_fortran_env, only: int8
    use fortimg
    implicit none
    integer :: failures
    failures = 0
    call check_few_colours()
    call check_transparency()
    call check_gradient()
    call check_noise()
    call check_animation()
    if (failures > 0) error stop "gif encoding tests failed"
    print '(a)', "gif encoding: all checks passed"

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

    function picture(w, h, kind) result(img)
        !! kind 1: (3x + 5y) mod 6 of six colours; 2: a gradient; 3: noise of
        !! six colours.
        integer, intent(in) :: w, h, kind
        type(image_t) :: img
        integer, parameter :: COLS(3, 0:5) = reshape([255, 0, 0, 0, 128, 0, 0, 0, 255, 255, 255, 0, &
            0, 0, 0, 200, 100, 50], [3, 6])
        integer :: x, y, c, seed
        img%width = w
        img%height = h
        img%channels = 4
        allocate (img%pixels(4, w, h))
        seed = 12345
        do y = 1, h
            do x = 1, w
                select case (kind)
                case (1)
                    c = mod(3 * (x - 1) + 5 * (y - 1), 6)
                    img%pixels(1:3, x, y) = byte(COLS(:, c))
                case (2)
                    img%pixels(1:3, x, y) = byte([4 * (x - 1), 4 * (y - 1), 128])
                case default
                    seed = mod(1103515245 * seed + 12345, 2147483647)
                    if (seed < 0) seed = seed + 2147483647
                    img%pixels(1:3, x, y) = byte(COLS(:, mod(seed / 7, 6)))
                end select
                img%pixels(4, x, y) = byte(255)
            end do
        end do
    end function picture

    subroutine round_trip(img, back)
        type(image_t), intent(in) :: img
        type(image_t), intent(out) :: back
        integer(int8), allocatable :: bytes(:)
        integer :: status
        call gif_encode([img], bytes)
        call gif_decode(bytes, back, status)
        call check(status == IMG_OK, "a written GIF decodes")
    end subroutine round_trip

    subroutine check_few_colours()
        type(image_t) :: img, back
        img = picture(21, 19, 1)
        call round_trip(img, back)
        call check(back%width == 21 .and. back%height == 19, "size kept")
        if (allocated(back%pixels)) call check(all(back%pixels == img%pixels), "six colours exactly")
    end subroutine check_few_colours

    subroutine check_transparency()
        type(image_t) :: img, back
        img = picture(21, 19, 1)
        img%pixels(4, 1:10, :) = 0_int8
        call round_trip(img, back)
        if (.not. allocated(back%pixels)) return
        call check(all(back%pixels(4, 1:10, :) == 0_int8), "transparent pixels stay transparent")
        call check(all(back%pixels(:, 11:, :) == img%pixels(:, 11:, :)), "the others keep their colours")
    end subroutine check_transparency

    subroutine check_gradient()
        type(image_t) :: img, back
        real :: err
        img = picture(64, 64, 2)
        call round_trip(img, back)
        if (.not. allocated(back%pixels)) return
        err = sum(abs(real(u8(back%pixels(1:3, :, :))) - real(u8(img%pixels(1:3, :, :))))) / (3.0 * 64 * 64)
        call check(err < 6.0, "4096 colours in 256 within 6 levels on average")
        call check(maxval(abs(u8(back%pixels(1:3, :, :)) - u8(img%pixels(1:3, :, :)))) <= 32, &
            "and no channel off by more than 32")
    end subroutine check_gradient

    subroutine check_noise()
        type(image_t) :: img, back
        img = picture(300, 200, 3)
        call round_trip(img, back)
        if (allocated(back%pixels)) call check(all(back%pixels == img%pixels), "noise past a full code table exactly")
    end subroutine check_noise

    subroutine check_animation()
        type(image_t) :: a, b, back
        integer(int8), allocatable :: bytes(:)
        integer :: status
        a = picture(21, 19, 1)
        b = picture(21, 19, 3)
        call gif_encode([a, b], bytes, delays=[5, 20])
        call gif_decode(bytes, back, status)
        call check(status == IMG_OK, "an animation decodes")
        if (allocated(back%pixels)) call check(all(back%pixels == a%pixels), "its first frame")
    end subroutine check_animation

    elemental integer(int8) function byte(v)
        integer, intent(in) :: v
        byte = int(merge(v - 256, v, v > 127), int8)
    end function byte

    elemental integer function u8(v)
        integer(int8), intent(in) :: v
        u8 = iand(int(v), 255)
    end function u8

end program test_gif_encode
