module simulation
  implicit none
  contains

  subroutine init_grid(grid, nx, ny) bind(c, name="init_grid")
    use iso_c_binding, only: c_int, c_double
    integer(c_int), value :: nx, ny
    real(c_double), intent(out) :: grid(nx, ny)
    integer :: i, j

    do j = 1, ny
      do i = 1, nx
        ! Center heat source
        if (abs(i - nx/2) < nx/5 .and. abs(j - ny/2) < ny/5) then
          grid(i, j) = 100.0
        else
          grid(i, j) = 0.0
        end if
      end do
    end do
  end subroutine init_grid

  subroutine step_grid(grid, next_grid, nx, ny, diff_rate) bind(c, name="step_grid")
    use iso_c_binding, only: c_int, c_double
    integer(c_int), value :: nx, ny
    real(c_double), value :: diff_rate
    real(c_double), intent(in) :: grid(nx, ny)
    real(c_double), intent(out) :: next_grid(nx, ny)
    integer :: i, j
    real(c_double) :: center, left, right, up, down

    do j = 1, ny
      do i = 1, nx
        center = grid(i, j)
        ! periodic or constant boundaries - let's use fixed boundaries (0.0 outside)
        if (i == 1 .or. i == nx .or. j == 1 .or. j == ny) then
            next_grid(i, j) = center
        else
            left = grid(i-1, j)
            right = grid(i+1, j)
            up = grid(i, j-1)
            down = grid(i, j+1)
            next_grid(i, j) = center + diff_rate * (left + right + up + down - 4.0 * center)
        end if
      end do
    end do
  end subroutine step_grid
end module simulation
