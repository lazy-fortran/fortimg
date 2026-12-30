module fortimg_feed
    !! A thread that works on data while they still grow, see fortimg_feed.c.
    !! On FortOS there is none, so `feed_start` gives NULL, as wherever no
    !! thread can be had, and the others are never called.
    use iso_c_binding, only: c_ptr, c_null_ptr, c_long, c_funptr
    implicit none
    private
    public :: feed_start, feed_put, feed_close, feed_wait, feed_join

#ifndef FORTIMG_FORTOS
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
#else
contains

    type(c_ptr) function feed_start(work, data, slot)
        type(c_funptr), value :: work
        type(c_ptr), value :: data, slot
        feed_start = c_null_ptr
    end function feed_start

    subroutine feed_put(f, avail)
        type(c_ptr), value :: f
        integer(c_long), value :: avail
    end subroutine feed_put

    subroutine feed_close(f)
        type(c_ptr), value :: f
    end subroutine feed_close

    integer(c_long) function feed_wait(f, need)
        type(c_ptr), value :: f
        integer(c_long), value :: need
        feed_wait = 0
    end function feed_wait

    subroutine feed_join(f)
        type(c_ptr), value :: f
    end subroutine feed_join
#endif
end module fortimg_feed
