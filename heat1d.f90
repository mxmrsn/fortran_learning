program heat1d
    use psplot
    implicit none
  
    integer, parameter :: dp = kind(1.0d0)
    integer, parameter :: n = 101
    real(dp), parameter :: L = 1.0_dp
    real(dp), parameter :: alpha = 0.01_dp
    real(dp), parameter :: dx = L / (n - 1)
    real(dp), parameter :: dt = 0.4_dp * dx*dx / alpha
    real(dp), parameter :: r = alpha * dt / dx**2
    integer, parameter :: nsteps = 500
  
    real(dp) :: x(n), u(n), u_new(n)
    integer :: i, step
  
    print *, "Stability r = ", r
  
    ! Grid
    do i = 1, n
      x(i) = (i - 1) * dx
    end do
  
    ! Initial condition: sine wave
    u = sin(3.1415926 * x)
  
    ! Open file to save x t u
    open(unit=10, file="heat.dat", status="replace")
  
    ! Time loop
    do step = 1, nsteps
      ! Update interior points
      u_new(2:n-1) = u(2:n-1) + r * (u(3:n) - 2.0_dp*u(2:n-1) + u(1:n-2))
  
      ! Boundary conditions
      u_new(1) = 0.0_dp
      u_new(n) = 0.0_dp
  
      u = u_new
  
      ! Write x, t, u to file every step
      do i = 1, n
        write(10,'(3f12.6)') x(i), step*dt, u(i)
      end do
      write(10,*)
    end do
  
    close(10)
  
    ! Plot the final time slice using plot_dat
    call plot_dat("heat.dat", "heat_final.ps", &
                  "1D Heat Equation – Final Temperature", nsteps*dt)
  
    print *, "Simulation complete."
  
  end program heat1d