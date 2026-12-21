module fortimg_png
    !! PNG (ISO/IEC 15948) decoding of every colour type, bit depth and Adam7
    !! interlacing, with chunk CRCs checked, and encoding of 8-bit images.
    !! 16-bit samples are rounded to 8 bits; tRNS becomes an alpha channel.
    use iso_fortran_env, only: int8, int32, int64
    use iso_c_binding, only: c_ptr, c_null_ptr, c_int, c_long, c_funptr, c_funloc, c_loc, &
        c_f_pointer, c_associated
    use fortzip, only: zlib_compress, zlib_decompress, crc32, ZIP_OK
    use fortimg_image, only: image_t, IMG_OK, IMG_ERR_FORMAT, IMG_ERR_CORRUPT, &
        IMG_ERR_UNSUPPORTED
    implicit none
    private
    public :: png_decode, png_encode, is_png

    integer(int8), parameter :: SIGNATURE(8) = int([-119, 80, 78, 71, 13, 10, 26, 10], int8)
    ! Adam7 passes: first column and row, column and row step.
    integer, parameter :: PASS_X0(7) = [0, 4, 0, 2, 0, 1, 0], PASS_Y0(7) = [0, 0, 4, 0, 2, &
        0, 1], PASS_DX(7) = [8, 8, 4, 4, 2, 2, 1], PASS_DY(7) = [8, 8, 8, 4, 4, 2, 2]

    type :: rows_t
        !! The rows of a PNG undone on a thread of their own while its data
        !! inflates: the inflating buffer (known from its first progress),
        !! what the header says, and the image they fill.
        type(c_ptr) :: feed = c_null_ptr, buf = c_null_ptr
        integer :: size = 0, ctype = 0, depth = 0, samples = 0, interlace = 0, npal = 0
        integer :: palette(4, 0:255) = 255, trns(3) = -1
        logical :: have_trns = .false., ok = .false.
        type(image_t) :: img
    end type rows_t

    interface
        type(c_ptr) function feed_start(work, data, slot) bind(c, name="fortimg_feed_start")
            import :: c_ptr, c_funptr
            type(c_funptr), value :: work
            type(c_ptr), value :: data, slot
        end function feed_start
        subroutine feed_put(f, avail) bind(c, name="fortimg_feed_put")
            import :: c_ptr, c_long
            type(c_ptr), value :: f
            integer(c_long), value :: avail
        end subroutine feed_put
        subroutine feed_close(f) bind(c, name="fortimg_feed_close")
            import :: c_ptr
            type(c_ptr), value :: f
        end subroutine feed_close
        integer(c_long) function feed_wait(f, need) bind(c, name="fortimg_feed_wait")
            import :: c_ptr, c_long
            type(c_ptr), value :: f
            integer(c_long), value :: need
        end function feed_wait
        subroutine feed_join(f) bind(c, name="fortimg_feed_join")
            import :: c_ptr
            type(c_ptr), value :: f
        end subroutine feed_join
    end interface

contains

    logical function is_png(bytes)
        integer(int8), intent(in) :: bytes(:)
        is_png = .false.
        if (size(bytes) < 8) return
        is_png = all(bytes(1:8) == SIGNATURE)
    end function is_png

    subroutine png_decode(bytes, img, status)
        integer(int8), intent(in) :: bytes(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer(int8), allocatable :: idat(:), grown(:)
        integer(int8), allocatable, target :: raw(:)
        type(rows_t), pointer :: rows
        logical :: done
        integer :: pos, length, nidat, width, height, depth, ctype, interlace, k
        integer :: npal, samples, palette(4, 0:255), trns(3)
        logical :: have_ihdr, have_trns, have_plte, have_idat, idat_done
        character(4) :: tag

        status = IMG_ERR_FORMAT
        if (.not. is_png(bytes)) return
        status = IMG_ERR_CORRUPT
        have_ihdr = .false.
        have_trns = .false.
        have_plte = .false.
        have_idat = .false.
        idat_done = .false.
        npal = 0
        palette = 255
        trns = -1
        nidat = 0
        allocate (idat(max(1024, size(bytes))))
        width = 0
        height = 0
        depth = 0
        ctype = 0
        interlace = 0
        pos = 9
        do
            if (pos + 11 > size(bytes)) return
            length = be32(bytes, pos)
            if (length < 0 .or. length > size(bytes) - pos - 11) return
            tag = transfer(bytes(pos + 4:pos + 7), tag)
            if (crc32(bytes(pos + 4:pos + 7 + length)) /= be32(bytes, pos + 8 + length)) then
                ! a damaged ancillary chunk (metadata) is skipped, as other
                ! decoders do; a damaged critical one spoils the image
                if (iachar(tag(1:1)) < iachar("a")) return
                pos = pos + 12 + length
                cycle
            end if
            if (.not. have_ihdr .and. tag /= "IHDR") return
            if (have_idat .and. tag /= "IDAT") idat_done = .true.
            select case (tag)
            case ("IHDR")
                if (have_ihdr .or. length /= 13) return
                have_ihdr = .true.
                width = be32(bytes, pos + 8)
                height = be32(bytes, pos + 12)
                depth = u8(bytes(pos + 16))
                ctype = u8(bytes(pos + 17))
                interlace = u8(bytes(pos + 20))
                if (width <= 0 .or. height <= 0) return
                if (u8(bytes(pos + 18)) /= 0 .or. u8(bytes(pos + 19)) /= 0) return
                if (interlace > 1) return
                if (.not. valid_depth(ctype, depth)) return
            case ("PLTE")
                if (mod(length, 3) /= 0 .or. length > 768 .or. length == 0) return
                npal = length / 3
                do k = 0, npal - 1
                    palette(1:3, k) = [u8(bytes(pos + 8 + 3 * k)), u8(bytes(pos + 9 + 3 * k)), &
                        u8(bytes(pos + 10 + 3 * k))]
                end do
                have_plte = .true.
            case ("tRNS")
                have_trns = .true.
                select case (ctype)
                case (0)
                    trns(1) = be16(bytes, pos + 8)
                case (2)
                    trns = [be16(bytes, pos + 8), be16(bytes, pos + 10), be16(bytes, pos + 12)]
                case (3)
                    do k = 0, min(255, length - 1)
                        palette(4, k) = u8(bytes(pos + 8 + k))
                    end do
                end select
            case ("IDAT")
                if (idat_done) return
                have_idat = .true.
                if (nidat + length > size(idat)) then
                    allocate (grown(2 * (nidat + length)))
                    grown(1:nidat) = idat(1:nidat)
                    call move_alloc(grown, idat)
                end if
                idat(nidat + 1:nidat + length) = bytes(pos + 8:pos + 7 + length)
                nidat = nidat + length
            case ("IEND")
                exit
            case default
                ! An unknown critical chunk (upper-case first letter) cannot be skipped.
                if (iachar(tag(1:1)) >= 65 .and. iachar(tag(1:1)) <= 90) then
                    status = IMG_ERR_UNSUPPORTED
                    return
                end if
            end select
            pos = pos + 12 + length
        end do
        if (.not. have_idat) return
        if (ctype == 3 .and. .not. have_plte) return

        samples = channels_of(ctype)
        allocate (rows)
        rows%size = raw_size(width, height, samples * depth, interlace)
        rows%ctype = ctype
        rows%depth = depth
        rows%samples = samples
        rows%interlace = interlace
        rows%palette = palette
        rows%npal = npal
        rows%have_trns = have_trns
        rows%trns = trns
        rows%img%width = width
        rows%img%height = height
        rows%img%channels = samples
        if (ctype == 3) rows%img%channels = 3
        if (have_trns .and. (ctype == 0 .or. ctype == 2 .or. ctype == 3)) &
            rows%img%channels = rows%img%channels + 1
        allocate (rows%img%pixels(rows%img%channels, width, height))
        ! the rows are undone on a thread while the data inflates, where a
        ! thread can be had and the size is known; else one after the other
        if (rows%size > 0) then
            ! the feed is in rows before its thread looks there
            if (c_associated(feed_start(c_funloc(rows_work), c_loc(rows), c_loc(rows%feed)))) continue
        end if
        done = .false.
        if (c_associated(rows%feed)) then
            call zlib_decompress(idat(1:nidat), raw, k, expected=rows%size, progress=rows_made, &
                context=c_loc(rows))
            call feed_close(rows%feed)
            call feed_join(rows%feed)
            done = k == ZIP_OK .and. rows%ok
        end if
        ! in sequence: without a thread, or for data running past its rows
        if (.not. done) then
            call zlib_decompress(idat(1:nidat), raw, k, expected=rows%size)
            if (k == ZIP_OK) done = unfilter_all(raw, rows%img, ctype, depth, samples, interlace, &
                palette, npal, have_trns, trns)
        end if
        if (done) then
            img%width = width
            img%height = height
            img%channels = rows%img%channels
            call move_alloc(rows%img%pixels, img%pixels)
            status = IMG_OK
        end if
        deallocate (rows)
    end subroutine png_decode

    subroutine rows_made(out, n, context)
        !! Inflate's progress: out(1:n) is final, for the rows' thread.
        integer(int8), intent(in), target :: out(:)
        integer, intent(in) :: n
        type(c_ptr), intent(in) :: context
        type(rows_t), pointer :: rows
        call c_f_pointer(context, rows)
        if (.not. c_associated(rows%buf)) rows%buf = c_loc(out)
        call feed_put(rows%feed, int(n, c_long))
    end subroutine rows_made

    integer(c_int) function rows_work(data) bind(c)
        !! The rows' thread: each row undone once inflate has made it.
        type(c_ptr), value :: data
        type(rows_t), pointer :: rows
        integer(int8), pointer :: raw(:)
        call c_f_pointer(data, rows)
        rows_work = 0
        if (feed_wait(rows%feed, 1_c_long) < 1) return
        call c_f_pointer(rows%buf, raw, [rows%size])
        rows%ok = unfilter_all(raw, rows%img, rows%ctype, rows%depth, rows%samples, rows%interlace, &
            rows%palette, rows%npal, rows%have_trns, rows%trns, rows%feed)
    end function rows_work

    logical function unfilter_all(raw, img, ctype, depth, samples, interlace, palette, npal, &
            have_trns, trns, feed) result(ok)
        !! Undo the row filters of every pass and store the pixels. raw is
        !! only read (inflate may still copy from it); with a feed each row is
        !! waited for until inflate has made it.
        integer(int8), intent(in) :: raw(:)
        type(image_t), intent(inout) :: img
        integer, intent(in) :: ctype, depth, samples, interlace, palette(4, 0:255), npal
        logical, intent(in) :: have_trns
        integer, intent(in) :: trns(3)
        type(c_ptr), intent(in), optional :: feed
        integer :: pass, x0, y0, dx, dy, pw, ph, stride, bpp, pos, y, npass
        integer, allocatable :: prev(:), cur(:), swap(:)
        integer(int8), allocatable :: row(:)
        ok = .false.
        bpp = max(1, samples * depth / 8)
        pos = 1
        npass = 1
        if (interlace == 1) npass = 7
        do pass = 1, npass
            if (interlace == 1) then
                x0 = PASS_X0(pass)
                y0 = PASS_Y0(pass)
                dx = PASS_DX(pass)
                dy = PASS_DY(pass)
            else
                x0 = 0
                y0 = 0
                dx = 1
                dy = 1
            end if
            pw = (img%width - x0 + dx - 1) / dx
            ph = (img%height - y0 + dy - 1) / dy
            if (pw <= 0 .or. ph <= 0) cycle
            stride = (pw * samples * depth + 7) / 8
            if (pos - 1 + ph * (stride + 1) > size(raw)) return
            ! the row above the first of a pass counts as zeros
            if (allocated(prev)) deallocate (prev)
            allocate (prev(stride), source=0)
            allocate (cur(stride), row(stride))
            do y = 0, ph - 1
                if (present(feed)) then
                    if (feed_wait(feed, int(pos + stride, c_long)) < pos + stride) return
                end if
                if (.not. unfilter_row(raw, pos, stride, bpp, prev, cur)) return
                row = int(cur - 256 * (cur / 128), int8)
                call store_row(row, img, y0 + y * dy + 1, x0, dx, pw, ctype, depth, samples, &
                    palette, npal, have_trns, trns)
                call move_alloc(prev, swap)
                call move_alloc(cur, prev)
                call move_alloc(swap, cur)
                pos = pos + stride + 1
            end do
            deallocate (cur, row)
        end do
        ok = .true.
    end function unfilter_all

    logical function unfilter_row(raw, pos, stride, bpp, up, cur) result(ok)
        !! raw(pos) is the filter type, raw(pos+1:pos+stride) the row; up the
        !! row above undone (zeros for the first of a pass); cur this row
        !! undone, as unsigned values (a call per byte would dominate).
        integer(int8), intent(in) :: raw(:)
        integer, intent(in) :: pos, stride, bpp, up(:)
        integer, intent(out) :: cur(:)
        integer :: i, a, c, p, pa, pb, pc, filter
        ok = .true.
        filter = iand(int(raw(pos)), 255)
        if (filter > 4) then
            ok = .false.
            return
        end if
        cur = iand(int(raw(pos + 1:pos + stride)), 255)
        select case (filter)
        case (1)
            do i = bpp + 1, stride
                cur(i) = iand(cur(i) + cur(i - bpp), 255)
            end do
        case (2)
            cur = iand(cur + up, 255)
        case (3)
            do i = 1, min(bpp, stride)
                cur(i) = iand(cur(i) + up(i) / 2, 255)
            end do
            do i = bpp + 1, stride
                cur(i) = iand(cur(i) + (cur(i - bpp) + up(i)) / 2, 255)
            end do
        case (4)
            do i = 1, min(bpp, stride)
                cur(i) = iand(cur(i) + up(i), 255)
            end do
            do i = bpp + 1, stride
                a = cur(i - bpp)
                c = up(i - bpp)
                p = a + up(i) - c
                pa = abs(p - a)
                pb = abs(p - up(i))
                pc = abs(p - c)
                if (pa <= pb .and. pa <= pc) then
                    cur(i) = iand(cur(i) + a, 255)
                else if (pb <= pc) then
                    cur(i) = iand(cur(i) + up(i), 255)
                else
                    cur(i) = iand(cur(i) + c, 255)
                end if
            end do
        end select
    end function unfilter_row

    subroutine store_row(row, img, y, x0, dx, pw, ctype, depth, samples, palette, npal, &
            have_trns, trns)
        integer(int8), intent(in) :: row(:)
        type(image_t), intent(inout) :: img
        integer, intent(in) :: y, x0, dx, pw, ctype, depth, samples, palette(4, 0:255), npal
        logical, intent(in) :: have_trns
        integer, intent(in) :: trns(3)
        integer :: i, x, s, v(4), raw16(3), idx
        if (depth == 8 .and. ctype /= 3 .and. .not. have_trns) then
            ! bytes as they are, the common case of photographs
            img%pixels(1:samples, x0 + 1:x0 + (pw - 1) * dx + 1:dx, y) = &
                reshape(row(1:pw * samples), [samples, pw])
            return
        end if
        do i = 0, pw - 1
            x = x0 + i * dx + 1
            do s = 1, samples
                v(s) = sample(row, i * samples + s - 1, depth)
                if (s <= 3) raw16(s) = v(s)
            end do
            select case (ctype)
            case (0)
                img%pixels(1, x, y) = s8(scale8(v(1), depth))
                if (have_trns) img%pixels(2, x, y) = s8(merge(0, 255, v(1) == trns(1)))
            case (2)
                do s = 1, 3
                    img%pixels(s, x, y) = s8(scale8(v(s), depth))
                end do
                if (have_trns) img%pixels(4, x, y) = s8(merge(0, 255, all(raw16 == trns)))
            case (3)
                idx = v(1)
                if (idx >= npal) idx = 0
                img%pixels(1:3, x, y) = [s8(palette(1, idx)), s8(palette(2, idx)), &
                    s8(palette(3, idx))]
                if (have_trns) img%pixels(4, x, y) = s8(palette(4, idx))
            case default
                do s = 1, samples
                    img%pixels(s, x, y) = s8(scale8(v(s), depth))
                end do
            end select
        end do
    end subroutine store_row

    pure integer function sample(row, index, depth) result(v)
        !! The index-th sample (from 0) of a row packed at `depth` bits.
        integer(int8), intent(in) :: row(:)
        integer, intent(in) :: index, depth
        integer :: bit
        select case (depth)
        case (16)
            v = 256 * u8(row(2 * index + 1)) + u8(row(2 * index + 2))
        case (8)
            v = u8(row(index + 1))
        case default
            bit = index * depth
            v = iand(ishft(u8(row(bit / 8 + 1)), -(8 - depth - mod(bit, 8))), 2**depth - 1)
        end select
    end function sample

    pure integer function scale8(v, depth)
        !! A sample at `depth` bits as 8 bits: exact for 1..8, rounded for 16.
        integer, intent(in) :: v, depth
        select case (depth)
        case (16)
            scale8 = (v * 255 + 32767) / 65535
        case (8)
            scale8 = v
        case default
            scale8 = v * 255 / (2**depth - 1)
        end select
    end function scale8

    subroutine png_encode(img, bytes, level)
        !! An 8-bit PNG of img (grey, grey+alpha, RGB or RGBA), not interlaced;
        !! each row gets the filter with the smallest sum of absolute values.
        type(image_t), intent(in) :: img
        integer(int8), allocatable, intent(out) :: bytes(:)
        integer, intent(in), optional :: level
        integer(int8), allocatable :: raw(:), z(:), cur(:), best(:), prev(:)
        integer :: ctype, stride, y, f, lvl, cost, best_cost, n, pos, best_filter
        integer, parameter :: CTYPE_OF(4) = [0, 4, 2, 6]
        integer(int8) :: ihdr(13)
        lvl = 6
        if (present(level)) lvl = level
        ctype = CTYPE_OF(img%channels)
        stride = img%width * img%channels
        allocate (raw(img%height * (stride + 1)), cur(stride), best(stride), prev(stride))
        prev = 0
        do y = 1, img%height
            best_cost = huge(1)
            do f = 0, 4
                call filter_row(reshape(img%pixels(:, :, y), [stride]), prev, img%channels, &
                    f, cur, y == 1)
                cost = sum(abs(int(cur)))
                if (cost < best_cost) then
                    best_cost = cost
                    best = cur
                    best_filter = f
                end if
            end do
            raw((y - 1) * (stride + 1) + 1) = int(best_filter, int8)
            raw((y - 1) * (stride + 1) + 2:y * (stride + 1)) = best
            prev = reshape(img%pixels(:, :, y), [stride])
        end do
        call zlib_compress(raw, z, lvl)
        ihdr = [be32_bytes(img%width), be32_bytes(img%height), 8_int8, int(ctype, int8), &
            0_int8, 0_int8, 0_int8]
        n = 8 + 25 + 12 + size(z) + 12
        allocate (bytes(n))
        bytes(1:8) = SIGNATURE
        pos = 9
        call put_chunk("IHDR", ihdr)
        call put_chunk("IDAT", z)
        call put_chunk("IEND", [integer(int8) ::])
    contains
        subroutine put_chunk(tag, data)
            character(4), intent(in) :: tag
            integer(int8), intent(in) :: data(:)
            integer :: k
            bytes(pos:pos + 3) = be32_bytes(size(data))
            bytes(pos + 4:pos + 7) = [(int(iachar(tag(k:k)), int8), k = 1, 4)]
            bytes(pos + 8:pos + 7 + size(data)) = data
            bytes(pos + 8 + size(data):pos + 11 + size(data)) = &
                be32_bytes(int(crc32(bytes(pos + 4:pos + 7 + size(data)))))
            pos = pos + 12 + size(data)
        end subroutine put_chunk
    end subroutine png_encode

    pure subroutine filter_row(row, prev, bpp, f, out, first)
        integer(int8), intent(in) :: row(:), prev(:)
        integer, intent(in) :: bpp, f
        integer(int8), intent(out) :: out(:)
        logical, intent(in) :: first
        integer :: i, a, b, c, p, pa, pb, pc, v
        do i = 1, size(row)
            a = 0
            b = 0
            c = 0
            if (i > bpp) a = u8(row(i - bpp))
            if (.not. first) b = u8(prev(i))
            if (.not. first .and. i > bpp) c = u8(prev(i - bpp))
            select case (f)
            case (0)
                v = 0
            case (1)
                v = a
            case (2)
                v = b
            case (3)
                v = (a + b) / 2
            case default
                p = a + b - c
                pa = abs(p - a)
                pb = abs(p - b)
                pc = abs(p - c)
                if (pa <= pb .and. pa <= pc) then
                    v = a
                else if (pb <= pc) then
                    v = b
                else
                    v = c
                end if
            end select
            out(i) = s8(iand(u8(row(i)) - v, 255))
        end do
    end subroutine filter_row

    pure integer function raw_size(width, height, bits, interlace) result(n)
        !! The bytes of the filtered rows of every pass (a filter byte each),
        !! or 0 where it would not fit an integer.
        integer, intent(in) :: width, height, bits, interlace
        integer(int64) :: total, pw, ph
        integer :: pass, npass
        npass = merge(7, 1, interlace == 1)
        total = 0
        do pass = 1, npass
            if (interlace == 1) then
                pw = (width - PASS_X0(pass) + PASS_DX(pass) - 1) / PASS_DX(pass)
                ph = (height - PASS_Y0(pass) + PASS_DY(pass) - 1) / PASS_DY(pass)
            else
                pw = width
                ph = height
            end if
            if (pw <= 0 .or. ph <= 0) cycle
            total = total + ph * ((pw * bits + 7) / 8 + 1)
        end do
        n = int(min(total, int(huge(1), int64)))
        if (total > huge(1)) n = 0
    end function raw_size

    pure logical function valid_depth(ctype, depth)
        integer, intent(in) :: ctype, depth
        select case (ctype)
        case (0)
            valid_depth = any(depth == [1, 2, 4, 8, 16])
        case (3)
            valid_depth = any(depth == [1, 2, 4, 8])
        case (2, 4, 6)
            valid_depth = any(depth == [8, 16])
        case default
            valid_depth = .false.
        end select
    end function valid_depth

    pure integer function channels_of(ctype)
        integer, intent(in) :: ctype
        select case (ctype)
        case (0, 3)
            channels_of = 1
        case (4)
            channels_of = 2
        case (2)
            channels_of = 3
        case default
            channels_of = 4
        end select
    end function channels_of

    pure integer function be32(b, pos)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: pos
        be32 = ior(ior(ishft(u8(b(pos)), 24), ishft(u8(b(pos + 1)), 16)), &
            ior(ishft(u8(b(pos + 2)), 8), u8(b(pos + 3))))
    end function be32

    pure integer function be16(b, pos)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: pos
        be16 = 256 * u8(b(pos)) + u8(b(pos + 1))
    end function be16

    pure function be32_bytes(v) result(b)
        integer, intent(in) :: v
        integer(int8) :: b(4)
        b = [s8(ibits(v, 24, 8)), s8(ibits(v, 16, 8)), s8(ibits(v, 8, 8)), s8(ibits(v, 0, 8))]
    end function be32_bytes

    pure integer function u8(b)
        integer(int8), intent(in) :: b
        u8 = iand(int(b), 255)
    end function u8

    pure integer(int8) function s8(v)
        integer, intent(in) :: v
        s8 = int(iand(v, 255) - 256 * (iand(v, 255) / 128), int8)
    end function s8

end module fortimg_png
