module simulation
  implicit none
  contains

  subroutine init_grid(h, u, v, t_temp, q_moist, z_terr, nx, ny) bind(c, name="init_grid")
    use iso_c_binding, only: c_int, c_double
    integer(c_int), value :: nx, ny
    real(c_double), intent(out) :: h(nx, ny), u(nx, ny), v(nx, ny)
    real(c_double), intent(out) :: t_temp(nx, ny), q_moist(nx, ny), z_terr(nx, ny)
    integer :: i, j
    real(c_double) :: lat_factor

    do j = 1, ny
      lat_factor = abs(j - ny/2.0_c_double) / (ny/2.0_c_double)
      do i = 1, nx
        u(i, j) = 0.0
        v(i, j) = 0.0
        h(i, j) = 1.0
        q_moist(i, j) = 0.0
        z_terr(i, j) = 0.0
        
        ! Equator hot, poles cold
        t_temp(i, j) = 30.0 - 20.0 * lat_factor
        
        ! Introduce a mountain range in the middle-left
        if (i > nx/4 .and. i < nx/4 + nx/10 .and. j > ny/4 .and. j < 3*ny/4) then
           z_terr(i, j) = 0.8 * sin(real(i - nx/4)/real(nx/10) * 3.14159)
        end if
      end do
    end do
  end subroutine init_grid

  subroutine step_grid(h, u, v, t_temp, q_moist, z_terr, &
                       h_nxt, u_nxt, v_nxt, t_nxt, q_nxt, nx, ny) bind(c, name="step_grid")
    use iso_c_binding, only: c_int, c_double
    integer(c_int), value :: nx, ny
    real(c_double), intent(in) :: h(nx, ny), u(nx, ny), v(nx, ny)
    real(c_double), intent(in) :: t_temp(nx, ny), q_moist(nx, ny), z_terr(nx, ny)
    real(c_double), intent(out) :: h_nxt(nx, ny), u_nxt(nx, ny), v_nxt(nx, ny)
    real(c_double), intent(out) :: t_nxt(nx, ny), q_nxt(nx, ny)
    
    integer :: i, j, ip, im, jp, jm
    real(c_double) :: g, dt, dx, dy, f_cor
    real(c_double) :: U0_n, U0_s, U0_e, U0_w
    real(c_double) :: U1_n, U1_s, U1_e, U1_w
    real(c_double) :: U2_n, U2_s, U2_e, U2_w
    real(c_double) :: F0_e, F0_w, F1_e, F1_w, F2_e, F2_w
    real(c_double) :: G0_n, G0_s, G1_n, G1_s, G2_n, G2_s
    real(c_double) :: U1_nxt, U2_nxt
    real(c_double) :: H_e, H_w, H_n, H_s
    real(c_double) :: lat_factor, eq_temp
    
    g = 9.81
    dt = 0.03
    dx = 1.0
    dy = 1.0

    do j = 1, ny
      lat_factor = abs(j - ny/2.0_c_double) / (ny/2.0_c_double)
      eq_temp = 30.0 - 20.0 * lat_factor
      
      do i = 1, nx
        ip = i + 1; if (ip > nx) ip = 1
        im = i - 1; if (im < 1) im = nx
        jp = j + 1; if (jp > ny) jp = 1
        jm = j - 1; if (jm < 1) jm = ny

        ! Coriolis effect (opposite signs in hemispheres)
        f_cor = 0.2 * (real(j - ny/2) / real(ny/2))

        ! Effective pressure depends on fluid height (h), terrain (z) and air temp (t)
        H_e = h(ip, j) + z_terr(ip, j) + 0.003 * t_temp(ip, j)
        H_w = h(im, j) + z_terr(im, j) + 0.003 * t_temp(im, j)
        H_n = h(i, jp) + z_terr(i, jp) + 0.003 * t_temp(i, jp)
        H_s = h(i, jm) + z_terr(i, jm) + 0.003 * t_temp(i, jm)

        U0_n = h(i, jp); U1_n = h(i, jp)*u(i, jp); U2_n = h(i, jp)*v(i, jp)
        U0_s = h(i, jm); U1_s = h(i, jm)*u(i, jm); U2_s = h(i, jm)*v(i, jm)
        U0_e = h(ip, j); U1_e = h(ip, j)*u(ip, j); U2_e = h(ip, j)*v(ip, j)
        U0_w = h(im, j); U1_w = h(im, j)*u(im, j); U2_w = h(im, j)*v(im, j)

        F0_e = U1_e; F1_e = U1_e**2/max(0.1_c_double, U0_e) + 0.5*g*H_e**2; F2_e = U1_e*U2_e/max(0.1_c_double, U0_e)
        F0_w = U1_w; F1_w = U1_w**2/max(0.1_c_double, U0_w) + 0.5*g*H_w**2; F2_w = U1_w*U2_w/max(0.1_c_double, U0_w)

        G0_n = U2_n; G1_n = U1_n*U2_n/max(0.1_c_double, U0_n); G2_n = U2_n**2/max(0.1_c_double, U0_n) + 0.5*g*H_n**2
        G0_s = U2_s; G1_s = U1_s*U2_s/max(0.1_c_double, U0_s); G2_s = U2_s**2/max(0.1_c_double, U0_s) + 0.5*g*H_s**2

        h_nxt(i,j) = 0.25*(U0_n+U0_s+U0_e+U0_w) - 0.5*dt/dx*(F0_e-F0_w) - 0.5*dt/dy*(G0_n-G0_s)
        U1_nxt = 0.25*(U1_n+U1_s+U1_e+U1_w) - 0.5*dt/dx*(F1_e-F1_w) - 0.5*dt/dy*(G1_n-G1_s)
        U2_nxt = 0.25*(U2_n+U2_s+U2_e+U2_w) - 0.5*dt/dx*(F2_e-F2_w) - 0.5*dt/dy*(G2_n-G2_s)
        
        ! Apply Coriolis
        U1_nxt = U1_nxt + f_cor * U2_nxt * dt
        U2_nxt = U2_nxt - f_cor * U1_nxt * dt

        ! Terrain friction slows down wind over mountains
        if (z_terr(i, j) > 0.05) then
           U1_nxt = U1_nxt * 0.90
           U2_nxt = U2_nxt * 0.90
        end if

        h_nxt(i,j) = max(0.1_c_double, h_nxt(i,j) * 0.999 + 1.0 * 0.001)
        u_nxt(i,j) = (U1_nxt / h_nxt(i,j)) * 0.99
        v_nxt(i,j) = (U2_nxt / h_nxt(i,j)) * 0.99
        
        ! Lax-Friedrichs Advection for Temperature & Moisture
        t_nxt(i,j) = 0.25*(t_temp(i,jp)+t_temp(i,jm)+t_temp(ip,j)+t_temp(im,j)) &
                     - 0.5*dt/dx*u(i,j)*(t_temp(ip,j)-t_temp(im,j)) &
                     - 0.5*dt/dy*v(i,j)*(t_temp(i,jp)-t_temp(i,jm))
                     
        q_nxt(i,j) = 0.25*(q_moist(i,jp)+q_moist(i,jm)+q_moist(ip,j)+q_moist(im,j)) &
                     - 0.5*dt/dx*u(i,j)*(q_moist(ip,j)-q_moist(im,j)) &
                     - 0.5*dt/dy*v(i,j)*(q_moist(i,jp)-q_moist(i,jm))

        ! Cloud Condensation / Rain
        if (q_nxt(i,j) > 1.0 .and. t_nxt(i,j) < 15.0) then
            q_nxt(i,j) = q_nxt(i,j) * 0.8 ! Loses moisture (precipitation)
            t_nxt(i,j) = t_nxt(i,j) + 1.5 ! Latent heat release warms air
        end if
        
        ! Sun heating / Radiation cooling (moves toward baseline eq_temp)
        t_nxt(i,j) = t_nxt(i,j) * 0.999 + eq_temp * 0.001
        
        ! Ocean evaporation (if terrain is low)
        if (z_terr(i, j) < 0.01) then
           q_nxt(i,j) = q_nxt(i,j) + 0.01 * max(0.0_c_double, t_nxt(i,j) - 10.0)
           q_nxt(i,j) = min(2.5_c_double, q_nxt(i,j))
        end if
        
        ! Clamp values to prevent NaN / Inf blowing up the simulation
        h_nxt(i,j) = min(5.0_c_double, max(0.1_c_double, h_nxt(i,j)))
        u_nxt(i,j) = min(10.0_c_double, max(-10.0_c_double, u_nxt(i,j)))
        v_nxt(i,j) = min(10.0_c_double, max(-10.0_c_double, v_nxt(i,j)))
        t_nxt(i,j) = min(100.0_c_double, max(-50.0_c_double, t_nxt(i,j)))
        q_nxt(i,j) = min(10.0_c_double, max(0.0_c_double, q_nxt(i,j)))
        
        ! Emergency NaN recovery
        if (h_nxt(i,j) /= h_nxt(i,j)) h_nxt(i,j) = 1.0_c_double
        if (u_nxt(i,j) /= u_nxt(i,j)) u_nxt(i,j) = 0.0_c_double
        if (v_nxt(i,j) /= v_nxt(i,j)) v_nxt(i,j) = 0.0_c_double
        if (t_nxt(i,j) /= t_nxt(i,j)) t_nxt(i,j) = eq_temp
        if (q_nxt(i,j) /= q_nxt(i,j)) q_nxt(i,j) = 0.0_c_double

      end do
    end do
  end subroutine step_grid
  
  subroutine interact(h, u, v, t_temp, q_moist, z_terr, nx, ny, cx, cy, brush_type, val) bind(c, name="interact")
    use iso_c_binding, only: c_int, c_double
    integer(c_int), value :: nx, ny, cx, cy, brush_type
    real(c_double), value :: val
    real(c_double), intent(inout) :: h(nx, ny), u(nx, ny), v(nx, ny)
    real(c_double), intent(inout) :: t_temp(nx, ny), q_moist(nx, ny), z_terr(nx, ny)
    integer :: i, j
    real(c_double) :: dist, effect
    
    do j = 1, ny
      do i = 1, nx
        dist = sqrt(real((i - cx)**2 + (j - cy)**2))
        if (dist < nx/10.0) then
          effect = val * (1.0 - dist/(nx/10.0))
          if (brush_type == 1) then
             h(i, j) = h(i, j) + effect
          else if (brush_type == 2) then
             t_temp(i, j) = t_temp(i, j) + effect * 10.0
          else if (brush_type == 3) then
             q_moist(i, j) = max(0.0_c_double, q_moist(i, j) + effect * 2.0)
          else if (brush_type == 4) then
             z_terr(i, j) = max(0.0_c_double, z_terr(i, j) + effect)
          end if
        end if
      end do
    end do
  end subroutine interact

end module simulation
