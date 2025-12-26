module psplot
    implicit none
    integer, parameter :: dp = kind(1.0d0) ! dual-precision type
    private
    public :: plot_dat
  
  contains
  
    subroutine plot_dat(datfile, psfile, title, t_target)
      ! Reads a 3-column file (x t u) and plots u vs x at specified time
      character(len=*), intent(in) :: datfile, psfile, title
      real(dp), intent(in) :: t_target
  
      integer, parameter :: maxn = 100000
      real :: x(maxn), y(maxn)
      real :: xval, tval, uval
      integer :: n, ios
      real :: xmin, xmax, ymin, ymax
      real :: sx, sy, px, py
      real :: eps
  
      eps = 1.0e-6
      n = 0
  
      ! Read the file and select points at t_target
      open(10, file=datfile, status="old")
      do
        read(10, *, iostat=ios) xval, tval, uval
        if (ios /= 0) exit
        if (abs(tval - t_target) < eps) then
          n = n + 1
          x(n) = xval
          y(n) = uval
        end if
      end do
      close(10)
  
      if (n < 2) stop "No data found for requested time"
  
      xmin = minval(x(1:n))
      xmax = maxval(x(1:n))
      ymin = minval(y(1:n))
      ymax = maxval(y(1:n))
      if (ymax == ymin) ymax = ymin + 1.0
  
      open(20, file=psfile, status="replace")
      write(20,*) "%!PS-Adobe-3.0"
      write(20,*) "%%BoundingBox: 0 0 600 400"
      write(20,*) "/Times-Roman findfont 12 scalefont setfont"
  
      ! Title
      write(20,*) "300 370 moveto"
      write(20,'(a)') "(" // trim(title) // ") show"
  
      ! Axes
      write(20,*) "newpath"
      write(20,*) "80 80 moveto 520 80 lineto"  ! X axis
      write(20,*) "80 80 moveto 80 320 lineto"  ! Y axis
      write(20,*) "stroke"
  
      ! Scaling factors
      sx = 440.0 / (xmax - xmin)
      sy = 240.0 / (ymax - ymin)
  
      ! Plot curve
      write(20,*) "newpath"
      do ios = 1, n
        px = 80.0 + (x(ios) - xmin) * sx
        py = 80.0 + (y(ios) - ymin) * sy
        if (ios == 1) then
          write(20,'(2f10.3,a)') px, py, " moveto"
        else
          write(20,'(2f10.3,a)') px, py, " lineto"
        end if
      end do
      write(20,*) "stroke showpage"
      close(20)
  
      print *, "PostScript plot written to ", trim(psfile)
  
    end subroutine plot_dat
  
  end module psplot