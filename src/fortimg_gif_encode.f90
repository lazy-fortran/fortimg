module fortimg_gif_encode
    !! GIF89a images: one frame, or an animation of frames of one size with
    !! their delays, looping. Each frame has its own palette: its colours
    !! where they are at most 256, else 255 found by median cut on 5 bits per
    !! channel. Pixels with alpha below 128 are transparent.
    use iso_fortran_env, only: int8, int32
    use fortimg_image, only: image_t, image_convert
    implicit none
    private

    public :: gif_encode

    type :: byte_buf_t
        integer(int8), allocatable :: data(:)
        integer :: n = 0
    contains
        procedure :: add => buf_add
        procedure :: add16 => buf_add16
        procedure :: add_str => buf_add_str
        procedure :: add_bytes => buf_add_bytes
    end type byte_buf_t

contains

    subroutine gif_encode(frames, bytes, delays, loop)
        !! frames(:) of one size (the first's) as a GIF; delays(:) in
        !! hundredths of a second (default 10), `loop` times over (0, the
        !! default, for ever). An animation clears each frame before the next.
        type(image_t), intent(in) :: frames(:)
        integer(int8), allocatable, intent(out) :: bytes(:)
        integer, intent(in), optional :: delays(:)
        integer, intent(in), optional :: loop
        type(byte_buf_t) :: b
        type(image_t) :: f
        integer :: k, w, h, delay, reps
        integer(int32), allocatable :: palette(:)
        integer, allocatable :: idx(:)
        logical :: clear
        allocate (bytes(0))
        if (size(frames) == 0) return
        w = frames(1)%width
        h = frames(1)%height
        if (w <= 0 .or. h <= 0) return
        reps = 0
        if (present(loop)) reps = max(0, loop)
        call b%add_str("GIF89a")
        call b%add16(w)
        call b%add16(h)
        ! no global colour table, background 0, square pixels
        call b%add([0, 0, 0])
        if (size(frames) > 1) then
            call b%add([33, 255, 11])
            call b%add_str("NETSCAPE2.0")
            call b%add([3, 1])
            call b%add16(reps)
            call b%add([0])
        end if
        clear = size(frames) > 1
        do k = 1, size(frames)
            f = frames(k)
            if (f%channels /= 4) call image_convert(f, 4)
            delay = 10
            if (present(delays)) then
                if (k <= size(delays)) delay = delays(k)
            end if
            call frame_indices(f, w, h, palette, idx)
            call frame_out(b, palette, idx, w, h, delay, clear)
        end do
        call b%add([59])
        bytes = b%data(1:b%n)
    end subroutine gif_encode

    subroutine frame_out(b, palette, idx, w, h, delay, clear)
        !! A frame's control extension, descriptor, colour table and data;
        !! palette(1) is transparent when it is the key -1.
        type(byte_buf_t), intent(inout) :: b
        integer(int32), intent(in) :: palette(:)
        integer, intent(in) :: idx(:), w, h, delay
        logical, intent(in) :: clear
        integer :: bits, n, k, flags
        logical :: transparent
        n = size(palette)
        bits = 1
        do while (2**bits < n)
            bits = bits + 1
        end do
        transparent = palette(1) == -1
        flags = 0
        if (transparent) flags = 1
        if (clear) flags = flags + 8
        call b%add([33, 249, 4, flags])
        call b%add16(max(0, delay))
        call b%add([0, 0])
        call b%add([44])
        call b%add16(0)
        call b%add16(0)
        call b%add16(w)
        call b%add16(h)
        call b%add([128 + bits - 1])
        do k = 1, 2**bits
            if (k <= n .and. palette(min(k, n)) >= 0) then
                call b%add([ibits(palette(k), 16, 8), ibits(palette(k), 8, 8), ibits(palette(k), 0, 8)])
            else
                call b%add([0, 0, 0])
            end if
        end do
        call lzw_out(b, idx, max(2, bits))
    end subroutine frame_out

    subroutine frame_indices(f, w, h, palette, idx)
        !! The palette (0xRRGGBB, -1 for transparent) and colour numbers
        !! (0-based, row by row) of an RGBA frame cut or padded to w x h.
        type(image_t), intent(in) :: f
        integer, intent(in) :: w, h
        integer(int32), allocatable, intent(out) :: palette(:)
        integer, allocatable, intent(out) :: idx(:)
        integer(int32), allocatable :: rgb(:), sorted(:), colours(:)
        integer, allocatable :: counts(:), map(:)
        logical, allocatable :: clear(:)
        logical :: any_clear
        integer :: x, y, k, n, j
        allocate (rgb(w * h), clear(w * h), idx(w * h))
        clear = .true.
        rgb = 0
        do y = 1, min(h, f%height)
            do x = 1, min(w, f%width)
                k = (y - 1) * w + x
                clear(k) = u8(f%pixels(4, x, y)) < 128
                rgb(k) = ishft(u8(f%pixels(1, x, y)), 16) + ishft(u8(f%pixels(2, x, y)), 8) + u8(f%pixels(3, x, y))
            end do
        end do
        any_clear = any(clear)
        ! the distinct colours, with how often they occur
        sorted = pack(rgb, .not. clear)
        call sort(sorted)
        allocate (colours(size(sorted)), counts(size(sorted)))
        n = 0
        do k = 1, size(sorted)
            if (n > 0) then
                if (colours(n) == sorted(k)) then
                    counts(n) = counts(n) + 1
                    cycle
                end if
            end if
            n = n + 1
            colours(n) = sorted(k)
            counts(n) = 1
        end do
        if (n + merge(1, 0, any_clear) <= 256) then
            palette = colours(1:n)
        else
            palette = median_cut(colours(1:n), counts(1:n), 256 - merge(1, 0, any_clear))
        end if
        if (any_clear) palette = [-1_int32, palette]
        j = merge(1, 0, any_clear)
        ! each colour's nearest entry, found once per distinct colour
        allocate (map(n))
        do k = 1, n
            map(k) = nearest(palette(j + 1:), colours(k)) + j - 1
        end do
        do k = 1, w * h
            if (clear(k)) then
                idx(k) = 0
            else
                idx(k) = map(find(colours(1:n), rgb(k)))
            end if
        end do
    end subroutine frame_indices

    function median_cut(colours, counts, m) result(palette)
        !! At most m colours: boxes of 5-bit colours split at the weighted
        !! median of their widest channel, each box's weighted mean.
        integer(int32), intent(in) :: colours(:)
        integer, intent(in) :: counts(:), m
        integer(int32), allocatable :: palette(:)
        integer, allocatable :: q(:, :), order(:), lo(:), hi(:)
        integer :: nb, k, c, best, ch, span, a, z, half, acc, j
        real :: sums(3), wsum
        ch = 1
        ! the colours reduced to 5 bits per channel, kept with their counts
        allocate (q(4, size(colours)))
        do k = 1, size(colours)
            q(1, k) = ibits(colours(k), 19, 5)
            q(2, k) = ibits(colours(k), 11, 5)
            q(3, k) = ibits(colours(k), 3, 5)
            q(4, k) = k
        end do
        allocate (lo(m), hi(m))
        nb = 1
        lo(1) = 1
        hi(1) = size(colours)
        do while (nb < m)
            ! the box with the widest channel among those of two colours or more
            best = 0
            span = 0
            do k = 1, nb
                if (hi(k) <= lo(k)) cycle
                do c = 1, 3
                    if (maxval(q(c, lo(k):hi(k))) - minval(q(c, lo(k):hi(k))) > span) then
                        span = maxval(q(c, lo(k):hi(k))) - minval(q(c, lo(k):hi(k)))
                        best = k
                        ch = c
                    end if
                end do
            end do
            if (best == 0) exit
            a = lo(best)
            z = hi(best)
            order = sort_order(q(ch, a:z))
            q(:, a:z) = q(:, a + order - 1)
            ! the weighted median
            half = sum(counts(q(4, a:z))) / 2
            acc = 0
            do j = a, z - 1
                acc = acc + counts(q(4, j))
                if (acc >= half) exit
            end do
            j = min(j, z - 1)
            nb = nb + 1
            lo(nb) = j + 1
            hi(nb) = z
            hi(best) = j
        end do
        allocate (palette(nb))
        do k = 1, nb
            sums = 0.0
            wsum = 0.0
            do j = lo(k), hi(k)
                c = q(4, j)
                sums = sums + counts(c) * real([ibits(colours(c), 16, 8), ibits(colours(c), 8, 8), &
                    ibits(colours(c), 0, 8)])
                wsum = wsum + counts(c)
            end do
            sums = sums / max(1.0, wsum)
            palette(k) = ishft(nint(sums(1)), 16) + ishft(nint(sums(2)), 8) + nint(sums(3))
        end do
    end function median_cut

    integer function nearest(palette, c) result(best)
        !! The 1-based entry of palette nearest to colour c.
        integer(int32), intent(in) :: palette(:), c
        integer :: k, d, dmin, dr, dg, db
        best = 1
        dmin = huge(dmin)
        do k = 1, size(palette)
            dr = ibits(palette(k), 16, 8) - ibits(c, 16, 8)
            dg = ibits(palette(k), 8, 8) - ibits(c, 8, 8)
            db = ibits(palette(k), 0, 8) - ibits(c, 0, 8)
            d = dr * dr + dg * dg + db * db
            if (d < dmin) then
                dmin = d
                best = k
                if (d == 0) return
            end if
        end do
    end function nearest

    subroutine lzw_out(b, idx, min_code)
        !! Colour numbers compressed (LZW, codes of growing width, least
        !! significant bit first) in sub-blocks of at most 255 bytes.
        type(byte_buf_t), intent(inout) :: b
        integer, intent(in) :: idx(:), min_code
        integer, allocatable :: next(:, :)
        integer :: clear, eoi, avail, width, prefix, k, c, acc, nacc
        type(byte_buf_t) :: data
        allocate (next(0:4095, 0:255))
        clear = 2**min_code
        eoi = clear + 1
        acc = 0
        nacc = 0
        call b%add([min_code])
        call restart()
        call put(clear)
        if (size(idx) > 0) then
            prefix = idx(1)
            do k = 2, size(idx)
                c = idx(k)
                if (next(prefix, c) >= 0) then
                    prefix = next(prefix, c)
                    cycle
                end if
                call put(prefix)
                if (avail < 4096) then
                    next(prefix, c) = avail
                    ! the decoder widens its codes once it has made this one
                    if (avail == 2**width .and. width < 12) width = width + 1
                    avail = avail + 1
                else
                    call put(clear)
                    call restart()
                end if
                prefix = c
            end do
            call put(prefix)
        end if
        call put(eoi)
        if (nacc > 0) call data%add([iand(acc, 255)])
        do k = 1, data%n, 255
            call b%add([min(255, data%n - k + 1)])
            call b%add_bytes(data%data(k:min(data%n, k + 254)))
        end do
        call b%add([0])
    contains
        subroutine restart()
            next = -1
            avail = eoi + 1
            width = min_code + 1
        end subroutine restart

        subroutine put(code)
            integer, intent(in) :: code
            acc = ior(acc, ishft(code, nacc))
            nacc = nacc + width
            do while (nacc >= 8)
                call data%add([iand(acc, 255)])
                acc = ishft(acc, -8)
                nacc = nacc - 8
            end do
        end subroutine put
    end subroutine lzw_out

    ! --- helpers ---------------------------------------------------------------

    subroutine buf_add_bytes(b, v)
        class(byte_buf_t), intent(inout) :: b
        integer(int8), intent(in) :: v(:)
        integer(int8), allocatable :: grown(:)
        if (.not. allocated(b%data)) allocate (b%data(max(1024, size(v))))
        if (b%n + size(v) > size(b%data)) then
            allocate (grown(max(2 * size(b%data), b%n + size(v))))
            grown(1:b%n) = b%data(1:b%n)
            call move_alloc(grown, b%data)
        end if
        b%data(b%n + 1:b%n + size(v)) = v
        b%n = b%n + size(v)
    end subroutine buf_add_bytes

    subroutine buf_add(b, v)
        !! Bytes 0..255.
        class(byte_buf_t), intent(inout) :: b
        integer, intent(in) :: v(:)
        call b%add_bytes(int(merge(v - 256, v, v > 127), int8))
    end subroutine buf_add

    subroutine buf_add16(b, v)
        class(byte_buf_t), intent(inout) :: b
        integer, intent(in) :: v
        call b%add([iand(v, 255), iand(ishft(v, -8), 255)])
    end subroutine buf_add16

    subroutine buf_add_str(b, s)
        class(byte_buf_t), intent(inout) :: b
        character(*), intent(in) :: s
        integer :: k
        do k = 1, len(s)
            call b%add([iachar(s(k:k))])
        end do
    end subroutine buf_add_str

    elemental integer function u8(v)
        integer(int8), intent(in) :: v
        u8 = iand(int(v), 255)
    end function u8

    subroutine sort(a)
        !! Ascending, in place (heapsort).
        integer(int32), intent(inout) :: a(:)
        integer :: n, k, last
        integer(int32) :: t
        n = size(a)
        do k = n / 2, 1, -1
            call sift(k, n)
        end do
        do last = n, 2, -1
            t = a(1)
            a(1) = a(last)
            a(last) = t
            call sift(1, last - 1)
        end do
    contains
        subroutine sift(start, end)
            integer, intent(in) :: start, end
            integer :: root, child
            integer(int32) :: v
            root = start
            v = a(root)
            do
                child = 2 * root
                if (child > end) exit
                if (child < end) then
                    if (a(child + 1) > a(child)) child = child + 1
                end if
                if (a(child) <= v) exit
                a(root) = a(child)
                root = child
            end do
            a(root) = v
        end subroutine sift
    end subroutine sort

    function sort_order(v) result(order)
        !! The positions of v in ascending order of their values (0..31).
        integer, intent(in) :: v(:)
        integer, allocatable :: order(:)
        integer :: counts(0:32), k, at(0:31)
        allocate (order(size(v)))
        counts = 0
        do k = 1, size(v)
            counts(v(k) + 1) = counts(v(k) + 1) + 1
        end do
        do k = 1, 32
            counts(k) = counts(k) + counts(k - 1)
        end do
        at = counts(0:31)
        do k = 1, size(v)
            at(v(k)) = at(v(k)) + 1
            order(at(v(k))) = k
        end do
    end function sort_order

    integer function find(sorted, v) result(k)
        !! The position of v in ascending sorted(:), which holds it.
        integer(int32), intent(in) :: sorted(:), v
        integer :: lo, hi
        lo = 1
        hi = size(sorted)
        do while (lo < hi)
            k = (lo + hi) / 2
            if (sorted(k) < v) then
                lo = k + 1
            else
                hi = k
            end if
        end do
        k = lo
    end function find

end module fortimg_gif_encode
