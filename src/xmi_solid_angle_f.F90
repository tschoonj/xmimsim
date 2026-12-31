!Copyright (C) 2010-2019 Tom Schoonjans and Laszlo Vincze

!This program is free software: you can redistribute it and/or modify
!it under the terms of the GNU General Public License as published by
!the Free Software Foundation, either version 3 of the License, or
!(at your option) any later version.

!This program is distributed in the hope that it will be useful,
!but WITHOUT ANY WARRANTY; without even the implied warranty of
!MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!GNU General Public License for more details.

!You should have received a copy of the GNU General Public License
!along with this program.  If not, see <http://www.gnu.org/licenses/>.

#include "config.h"

MODULE xmimsim_solid_angle

USE :: xmimsim_aux
USE :: xmimsim_glib
USE :: omp_lib
USE, INTRINSIC :: ISO_C_BINDING
USE, INTRINSIC :: ISO_FORTRAN_ENV
USE :: easyRNG

INTEGER (C_LONG), PARAMETER :: grid_dims_r_n = 1024, grid_dims_theta_n = 1024
!INTEGER (C_LONG), PARAMETER :: grid_dims_r_n = 500, grid_dims_theta_n = 500
REAL (C_DOUBLE), PARAMETER :: M_PI = 3.14159265358979323846_C_DOUBLE

!32-point Gauss-Legendre rule on [-1,1] used by xmi_solid_angle_arc: nodes in
!ascending order, symmetric around 0, given as the correctly rounded values of
!the positive half. Being PARAMETERs they are read-only and shared between all
!threads (no initialisation, no threadprivate copies, no locking).
INTEGER, PARAMETER :: sa_gl_n = 32
REAL (C_DOUBLE), DIMENSION(sa_gl_n/2), PARAMETER :: sa_gl_xh = [ &
        4.8307665687738317317E-02_C_DOUBLE, 1.4447196158279648759E-01_C_DOUBLE, &
        2.3928736225213706468E-01_C_DOUBLE, 3.3186860228212766710E-01_C_DOUBLE, &
        4.2135127613063533270E-01_C_DOUBLE, 5.0689990893222935942E-01_C_DOUBLE, &
        5.8771575724076230429E-01_C_DOUBLE, 6.6304426693021523143E-01_C_DOUBLE, &
        7.3218211874028971131E-01_C_DOUBLE, 7.9448379596794238555E-01_C_DOUBLE, &
        8.4936761373256997043E-01_C_DOUBLE, 8.9632115576605209117E-01_C_DOUBLE, &
        9.3490607593773966677E-01_C_DOUBLE, 9.6476225558750638989E-01_C_DOUBLE, &
        9.8561151154526838170E-01_C_DOUBLE, 9.9726386184948156988E-01_C_DOUBLE ]
REAL (C_DOUBLE), DIMENSION(sa_gl_n/2), PARAMETER :: sa_gl_wh = [ &
        9.6540088514727798175E-02_C_DOUBLE, 9.5638720079274860963E-02_C_DOUBLE, &
        9.3844399080804566382E-02_C_DOUBLE, 9.1173878695763890811E-02_C_DOUBLE, &
        8.7652093004403811016E-02_C_DOUBLE, 8.3311924226946748595E-02_C_DOUBLE, &
        7.8193895787070311076E-02_C_DOUBLE, 7.2345794108848504589E-02_C_DOUBLE, &
        6.5822222776361849483E-02_C_DOUBLE, 5.8684093478535544197E-02_C_DOUBLE, &
        5.0998059262376174705E-02_C_DOUBLE, 4.2835898022226683024E-02_C_DOUBLE, &
        3.4273862913021431453E-02_C_DOUBLE, 2.5392065309262058792E-02_C_DOUBLE, &
        1.6274394730905670375E-02_C_DOUBLE, 7.0186100094700963614E-03_C_DOUBLE ]
REAL (C_DOUBLE), DIMENSION(sa_gl_n), PARAMETER :: &
sa_gl_x = [-sa_gl_xh(sa_gl_n/2:1:-1), sa_gl_xh], &
sa_gl_w = [sa_gl_wh(sa_gl_n/2:1:-1), sa_gl_wh]


TYPE, BIND(C) :: xmi_solid_angleC
        TYPE (C_PTR) :: solid_angles
        INTEGER (C_LONG) :: grid_dims_r_n
        INTEGER (C_LONG) :: grid_dims_theta_n
        TYPE (C_PTR) :: grid_dims_r_vals
        TYPE (C_PTR) :: grid_dims_theta_vals
ENDTYPE



CONTAINS

SUBROUTINE xmi_solid_angle_inputs_f(inputFPtr, solid_anglePtr)
        IMPLICIT NONE

        TYPE (C_PTR), VALUE, INTENT(IN) :: inputFPtr
        TYPE (C_PTR), INTENT(INOUT) :: solid_anglePtr

        TYPE (xmi_solid_angleC), POINTER :: solid_angle
        TYPE (xmi_solid_angleC) :: solid_angle_dummy
        TYPE (xmi_input), POINTER :: inputF

        REAL (C_DOUBLE), DIMENSION(2) :: grid_dims_r, grid_dims_theta
        REAL (C_DOUBLE), POINTER, DIMENSION(:) :: grid_dims_r_vals,&
        grid_dims_theta_vals

        REAL (C_DOUBLE), POINTER, DIMENSION(:,:) :: solid_angles
        INTEGER (C_INT) :: i,j

        REAL (C_DOUBLE), DIMENSION(:), ALLOCATABLE :: mu
        REAL (C_DOUBLE) :: Pabs, S1, S2
        REAL (C_DOUBLE) :: my_sum, myln
        REAL (C_DOUBLE), PARAMETER :: R1 = 0.00001, R2 = 0.99999
        INTEGER (C_INT) :: m
        REAL (C_DOUBLE) :: energy


        CALL C_F_POINTER(inputFPtr, inputF)

        !first step: determine grid dimensions
        !calculate distance from detector center to S1 and
        !S2

        !S1
        ALLOCATE(mu(inputF%composition%n_layers))
        my_sum = 0.0_C_DOUBLE

        IF (inputF%excitation%n_continuous > 1 .AND. &
        inputF%excitation%n_discrete > 0) THEN
                energy = MIN(inputF%excitation%continuous(1)%energy,&
                inputF%excitation%discrete(1)%energy)
        ELSEIF (inputF%excitation%n_continuous > 1) THEN
                energy = inputF%excitation%continuous(1)%energy
        ELSE
                energy = inputF%excitation%discrete(1)%energy
        ENDIF

        DO i = 1, inputF%composition%n_layers
                mu(i) = 0.0_C_DOUBLE
                DO j = 1, inputF%composition%layers(i)%n_elements
                        mu(i) = &
                        mu(i)+CS_Total_Kissel(inputF%composition%layers(i)%Z(j),&
                        energy)*&
                        inputF%composition%layers(i)%weight(j)
                ENDDO
                my_sum = my_sum + mu(i)*inputF%composition%layers(i)%density*&
                inputF%composition%layers(i)%thickness_along_Z
        ENDDO
        Pabs = -1.0_C_DOUBLE*expm1(-1.0_C_DOUBLE*my_sum)
        myln = -1.0_C_DOUBLE * log1p(-1.0*R1*Pabs)

#if DEBUG == 1
        WRITE (6, '(A, ES14.5)') 'S1 Pabs: ',Pabs
        WRITE (6, '(A, ES14.5)') 'S1 myln: ',myln
#endif

        my_sum = 0.0_C_DOUBLE

        DO i=1, inputF%composition%n_layers
                my_sum = my_sum +mu(i)*inputF%composition%layers(i)%density*&
                inputF%composition%layers(i)%thickness_along_Z
                IF (my_sum .GT. myln) THEN
                        m = i-1
                        EXIT
                ENDIF
        ENDDO


        my_sum = 0.0_C_DOUBLE

        DO i = 1, m
                my_sum = my_sum + (1.0_C_DOUBLE - (mu(i)*inputF%composition%layers(i)%&
                density)/(mu(m+1)*inputF%composition%layers(m+1)%&
                density))*inputF%composition%layers(i)%thickness_along_Z
        ENDDO

#if DEBUG == 1
        WRITE (6, '(A, ES14.5)') 'S1 my_sum: ',my_sum
        WRITE (6, '(A, ES14.5)') 'S1 my_sum plus: ',my_sum+&
        myln/(mu(m+1)*inputF%composition%layers(m+1)%density)
        WRITE (6, '(A, ES14.5)') 'S1 Z_coord_begin',inputF%composition%layers(1)%Z_coord_begin
#endif
        S1 = my_sum +myln/(mu(m+1)*inputF%composition%layers(m+1)%density) + &
                inputF%composition%layers(1)%Z_coord_begin


        !S2
        my_sum = 0.0_C_DOUBLE
        IF (inputF%excitation%n_continuous > 1 .AND. &
        inputF%excitation%n_discrete > 0) THEN
                energy =&
                MAX(inputF%excitation%continuous(inputF%excitation%n_continuous)%energy,&
                inputF%excitation%discrete(inputF%excitation%n_discrete)%energy)
        ELSEIF (inputF%excitation%n_continuous > 1) THEN
                energy = inputF%excitation%continuous(inputF%excitation%n_continuous)%energy
        ELSE
                energy = inputF%excitation%discrete(inputF%excitation%n_discrete)%energy
        ENDIF

        DO i = 1, inputF%composition%n_layers
                mu(i) = 0.0_C_DOUBLE
                DO j = 1, inputF%composition%layers(i)%n_elements
                        mu(i) = mu(i)&
                        +CS_Total_Kissel(inputF%composition%layers(i)%Z(j),&
                        energy)&
                        *inputF%composition%layers(i)%weight(j)
                ENDDO
                my_sum = my_sum + mu(i)*inputF%composition%layers(i)%density*&
                inputF%composition%layers(i)%thickness_along_Z
        ENDDO
        Pabs = -1.0_C_DOUBLE*expm1(-1.0_C_DOUBLE*my_sum)
        myln = -1.0_C_DOUBLE * log1p(-1.0*R2*Pabs)

#if DEBUG == 1
        WRITE (6, '(A, ES14.5)') 'S2 Pabs: ',Pabs
        WRITE (6, '(A, ES14.5)') 'S2 myln: ',myln
#endif
        my_sum = 0.0_C_DOUBLE
        DO i=1, inputF%composition%n_layers
                my_sum = my_sum +mu(i)*inputF%composition%layers(i)%density*&
                inputF%composition%layers(i)%thickness_along_Z
                IF (my_sum .GT. myln) THEN
                        m = i-1
                        EXIT
                ENDIF
        ENDDO


        my_sum = 0.0_C_DOUBLE

        DO i = 1, m
                my_sum = my_sum + (1.0_C_DOUBLE - (mu(i)*inputF%composition%layers(i)%&
                density)/(mu(m+1)*inputF%composition%layers(m+1)%&
                density))*inputF%composition%layers(i)%thickness_along_Z
        ENDDO

        S2 = my_sum +myln/(mu(m+1)*inputF%composition%layers(m+1)%density) + &
                inputF%composition%layers(1)%Z_coord_begin

#if DEBUG == 1
        WRITE (6, '(A,ES14.5)') 'S1 Fortran: ',&
        S1!-inputF%geometry%d_sample_source
        WRITE (6, '(A,ES14.5)') 'S2 Fortran: ',&
        S2!-inputF%geometry%d_sample_source
        WRITE (6, '(A,ES14.5)') 'old S1 Fortran: ',&
        inputF%composition%layers(1)%Z_coord_begin
        WRITE (6, '(A,ES14.5)') 'old S2 Fortran: ',&
        inputF%composition%layers(inputF%composition%n_layers)&
        %Z_coord_end
        !CALL xmi_exit(1)
#endif




        grid_dims_r(2) = MAX(xmi_distance_two_points([0.0_C_DOUBLE, 0.0_C_DOUBLE,S1],&
                                        inputF%geometry%p_detector_window),&
                                        xmi_distance_two_points([0.0_C_DOUBLE,&
                                        0.0_C_DOUBLE,S2],&
                                        inputF%geometry%p_detector_window))*1.25_C_DOUBLE
        grid_dims_r(1) = grid_dims_r(2)/grid_dims_r_n

        !calculate useful theta range
        grid_dims_theta(2) = M_PI/2.0_C_DOUBLE
        grid_dims_theta(1)= 0.00001_C_DOUBLE

        solid_anglePtr = g_malloc(C_SIZEOF(solid_angle_dummy))
        CALL C_F_POINTER(solid_anglePtr, solid_angle)

        solid_angle%solid_angles = g_malloc(xmi_sizeof_double * grid_dims_r_n * grid_dims_theta_n)
        CALL C_F_POINTER(solid_angle%solid_angles, solid_angles, &
                [grid_dims_r_n, grid_dims_theta_n])

        solid_angle%grid_dims_r_vals = g_malloc(xmi_sizeof_double * grid_dims_r_n)
        CALL C_F_POINTER(solid_angle%grid_dims_r_vals, grid_dims_r_vals, [grid_dims_r_n])

        solid_angle%grid_dims_theta_vals = g_malloc(xmi_sizeof_double * grid_dims_theta_n)
        CALL C_F_POINTER(solid_angle%grid_dims_theta_vals, grid_dims_theta_vals, [grid_dims_theta_n])

        DO i=1,grid_dims_r_n
                grid_dims_r_vals(i) = grid_dims_r(1) + &
                (grid_dims_r(2)-grid_dims_r(1))*REAL(i-1,C_DOUBLE)&
                /REAL(grid_dims_r_n-1,C_DOUBLE)
        ENDDO
        DO i=1,grid_dims_theta_n
                grid_dims_theta_vals(i) = grid_dims_theta(1) + &
                (grid_dims_theta(2)-grid_dims_theta(1))*REAL(i-1,C_DOUBLE)&
                /REAL(grid_dims_theta_n-1,C_DOUBLE)
        ENDDO



        solid_angles = 0.0_C_DOUBLE
        !put everything in the structure
        solid_angle%grid_dims_r_n = grid_dims_r_n
        solid_angle%grid_dims_theta_n = grid_dims_theta_n

ENDSUBROUTINE xmi_solid_angle_inputs_f

SUBROUTINE xmi_solid_angle_calculation(inputFPtr,&
solid_anglePtr,options)&
BIND(C,NAME='xmi_solid_angle_calculation')
        IMPLICIT NONE

        TYPE (C_PTR), VALUE, INTENT(IN) :: inputFPtr
        TYPE (C_PTR), INTENT(INOUT) :: solid_anglePtr
        TYPE (xmi_main_options), INTENT(IN) :: options
        TYPE (xmi_solid_angleC), POINTER :: solid_angle
        TYPE (xmi_input), POINTER :: inputF

        REAL (C_DOUBLE), POINTER, DIMENSION(:) :: grid_dims_r_vals,&
        grid_dims_theta_vals
        INTEGER (C_LONG) :: i,j
        REAL (C_DOUBLE), POINTER, DIMENSION(:,:) :: solid_angles
        INTEGER (C_INT) :: progress_percentage , grid_r_counter, percentage
        REAL (C_DOUBLE) :: a, c, H
        INTEGER (C_INT) :: collimator_present

        CALL C_F_POINTER(inputFPtr, inputF)

        ! first step: get a solid angle struct
        CALL xmi_solid_angle_inputs_f(inputFPtr, solid_anglePtr)

        CALL C_F_POINTER(solid_anglePtr, solid_angle)
        CALL C_F_POINTER(solid_angle%grid_dims_r_vals, &
                grid_dims_r_vals, [solid_angle%grid_dims_r_n])
        CALL C_F_POINTER(solid_angle%grid_dims_theta_vals, &
                grid_dims_theta_vals, [solid_angle%grid_dims_theta_n])
        CALL C_F_POINTER(solid_angle%solid_angles, solid_angles, &
                [solid_angle%grid_dims_r_n, solid_angle%grid_dims_theta_n])

        a = inputF%detector%detector_radius
        c = inputF%detector%collimator_radius
        H = inputF%geometry%collimator_height
        collimator_present = MERGE(1_C_INT, 0_C_INT, &
                inputF%detector%collimator_present)

        !second step: for every grid point calculate the solid angle
        grid_r_counter = 0
        progress_percentage = 1

!$omp parallel default(shared) private(j, percentage)&
!$omp num_threads(options%omp_num_threads)
!$omp do schedule(dynamic)
        DO i=1,grid_dims_r_n
           DO j=1,grid_dims_theta_n
                solid_angles(i,j) = xmi_solid_angle_exact(a, c, H,&
                collimator_present, grid_dims_r_vals(i), grid_dims_theta_vals(j))
           ENDDO

!$omp critical
           grid_r_counter = grid_r_counter + 1
           percentage = INT(REAL(grid_r_counter, C_DOUBLE) * 100 / grid_dims_r_n, C_INT)
           IF (percentage .GE. progress_percentage .AND.&
                options%verbose == 1_C_INT) THEN
                progress_percentage = progress_percentage + 1
                WRITE (output_unit,'(A,I3,A)')&
                'Solid angle calculation at ',percentage,' %'
           ENDIF
!$omp end critical
        ENDDO
!$omp end do
!$omp end parallel

        IF (options%verbose == 1_C_INT) THEN
                WRITE (output_unit,'(A)') &
                'Solid angle calculation finished'
        ENDIF

ENDSUBROUTINE xmi_solid_angle_calculation

FUNCTION xmi_solid_angle_arc(R, absd, rmd, z, u1, u2) RESULT(rv)
        !Solid angle contribution of the boundary of a disk of radius R in the
        !plane z=0, seen from a point at height z whose foot is at distance
        !absd from the disk centre (rmd = R-absd, passed separately to avoid
        !cancellation). Covers the two arcs u1 <= |psi| <= u2, 0 <= u1 < u2 <= pi,
        !with psi measured from the rim point nearest to the foot:
        !2 R Int_u1^u2 (R-absd*cos(psi))/(w*(w+z)) dpsi,
        !w**2 = rmd**2 + z**2 + 2 R absd (1-cos(psi)).
        !The substitution psi = eta*sinh(s) resolves the near-singularities of
        !the integrand at psi = +/- i*eta.
        IMPLICIT NONE
        REAL (C_DOUBLE), INTENT(IN) :: R, absd, rmd, z, u1, u2
        REAL (C_DOUBLE) :: rv
        REAL (C_DOUBLE) :: q, p, eta, s1, s2, sc, sh, e, u, omc, w, my_sum
        INTEGER :: i

        q = rmd*rmd + z*z
        p = 4.0_C_DOUBLE*R*absd
        !the map is nearly linear once eta exceeds 10
        IF (q .GE. 5.5E3_C_DOUBLE*p) THEN
                eta = 10.0_C_DOUBLE
        ELSE
                eta = 2.0_C_DOUBLE*ASINH(SQRT(q/p))
        ENDIF

        s1 = ASINH(u1/eta)
        s2 = ASINH(u2/eta)
        sc = 0.5_C_DOUBLE*(s1+s2)
        sh = 0.5_C_DOUBLE*(s2-s1)

        my_sum = 0.0_C_DOUBLE
        DO i=1,sa_gl_n
                e = EXP(sc + sh*sa_gl_x(i))
                u = 0.5_C_DOUBLE*eta*(e-1.0_C_DOUBLE/e)
                omc = 2.0_C_DOUBLE*SIN(0.5_C_DOUBLE*u)**2
                w = SQRT(q + 2.0_C_DOUBLE*R*absd*omc)
                my_sum = my_sum + sa_gl_w(i)*(rmd + absd*omc)/(w*(w+z))*&
                0.5_C_DOUBLE*eta*(e+1.0_C_DOUBLE/e)
        ENDDO

        rv = 2.0_C_DOUBLE*R*sh*my_sum
ENDFUNCTION xmi_solid_angle_arc

FUNCTION xmi_solid_angle_exact(a, c, H, collimator_present, r, theta) &
BIND(C,NAME='xmi_solid_angle_exact') RESULT(rv)
        !Solid angle subtended by a detector disk of radius a in the plane z=0,
        !centred on the origin, at the point (r*cos(theta), 0, r*sin(theta)).
        !With collimator_present /= 0, a conical collimator (opaque frustum
        !wall, aperture of radius c < a at height H) restricts the view.
        IMPLICIT NONE
        REAL (C_DOUBLE), VALUE, INTENT(IN) :: a, c, H, r, theta
        INTEGER (C_INT), VALUE, INTENT(IN) :: collimator_present
        REAL (C_DOUBLE) :: rv
        REAL (C_DOUBLE) :: rho, z, zh, D, R2, t, hc, a1, a2, dm, dp, at, dt

        rv = 0.0_C_DOUBLE
        rho = r*COS(theta)
        z = r*SIN(theta)

        IF (z .LE. 0.0_C_DOUBLE) RETURN

        IF (collimator_present == 0_C_INT) THEN
                rv = MAX(xmi_solid_angle_arc(a, rho, a-rho, z, 0.0_C_DOUBLE, M_PI), 0.0_C_DOUBLE)
                RETURN
        ELSEIF (z .LE. H) THEN
                !inside the collimator the wall does not block the detector,
                !outside it the wall blocks everything
                IF (rho .LE. a-(a-c)*z/H) &
                        rv = MAX(xmi_solid_angle_arc(a, rho, a-rho, z, 0.0_C_DOUBLE, M_PI), 0.0_C_DOUBLE)
                RETURN
        ENDIF

        !above the collimator: the visible part of the detector is its
        !intersection with the projection of the aperture from the point onto z=0,
        !a disk of radius R2 centred at a distance D from the origin, on the far side
        zh = z-H
        D = rho*H/zh
        R2 = c*z/zh

        IF (D .GE. a+R2) THEN
                RETURN
        ELSEIF (D .LE. R2-a) THEN
                rv = xmi_solid_angle_arc(a, rho, a-rho, z, 0.0_C_DOUBLE, M_PI)
        ELSEIF (D .LE. a-R2) THEN
                rv = xmi_solid_angle_arc(R2, D+rho, z*(c-rho)/zh, z, 0.0_C_DOUBLE, M_PI)
        ELSE
                !lens: t is the distance from the origin to the common chord and
                !hc its half length. The two arcs of the boundary nearly cancel
                !for a small lens far from the detector, so the angles have to be
                !accurate: a-t and D-t are written as products of differences
                dm = (rho*H-c*z)/zh
                dp = (rho*H+c*z)/zh
                at = (a-dm)*(dp-a)/(2.0_C_DOUBLE*D)
                t = a-at
                hc = SQRT(MAX(at*(2.0_C_DOUBLE*a-at), 0.0_C_DOUBLE))
                dt = ((D-a)*(D+a)+R2*R2)/(2.0_C_DOUBLE*D)
                a1 = ATAN2(hc, t)
                a2 = ATAN2(hc, dt)
                rv = xmi_solid_angle_arc(a, rho, a-rho, z, M_PI-a1, M_PI) + &
                xmi_solid_angle_arc(R2, D+rho, z*(c-rho)/zh, z, 0.0_C_DOUBLE, a2)
        ENDIF

        !a sliver of a lens can come out a few 1E-17 below zero
        rv = MAX(rv, 0.0_C_DOUBLE)
ENDFUNCTION xmi_solid_angle_exact

FUNCTION xmi_get_solid_angle(solid_angles, inputF, detector_solid_angle,&
coords)&
RESULT(rv)
        !let's use some of that cool Fortran 2003 floating point exception
        !handling as there seems to be a problem with the ACOS calls...
#if DEBUG == 1
        USE, INTRINSIC :: ieee_exceptions
#endif

        IMPLICIT NONE
        INTEGER (C_LONG) :: rv
        TYPE (xmi_solid_angle), INTENT(IN) :: solid_angles
        TYPE (xmi_input), INTENT(IN) :: inputF
        REAL (C_DOUBLE), INTENT(OUT) :: detector_solid_angle
        REAL (C_DOUBLE), DIMENSION(3), INTENT(IN) :: coords
        REAL (C_DOUBLE) :: r, theta
        REAL (C_DOUBLE), DIMENSION(3) :: dirv
        REAL (C_DOUBLE) :: temp_theta
        INTEGER (C_INT) :: pos_1, pos_2
#if DEBUG == 1
        LOGICAL, DIMENSION(3) :: flag_value

        CALL ieee_set_flag(ieee_usual,.FALSE.)
#endif

        rv = 0

        !calculate angle and distance
        r = xmi_distance_two_points(inputF%geometry%p_detector_window, coords)
        dirv = coords-inputF%geometry%p_detector_window
        CALL normalize_vector(dirv)



        temp_theta = ACOS(DOT_PRODUCT(dirv, inputF%geometry%n_detector_orientation))
#if DEBUG == 1
        CALL ieee_get_flag(ieee_usual, flag_value)
        IF (ANY(flag_value)) THEN
            WRITE (*,'(A,I)') &
           'FPE in xmi_solid angle line ',__LINE__
            STOP
        ENDIF
#endif

        IF (temp_theta .GT. M_PI/2.0_C_DOUBLE) THEN
                !supplement
                temp_theta = M_PI - temp_theta
        ENDIF

        !complement
        theta = (M_PI/2.0_C_DOUBLE) - temp_theta

        !this is bad...
        IF (theta .LT. solid_angles%grid_dims_theta_vals(1)) THEN
                rv = 0
                detector_solid_angle = 0.0_C_DOUBLE
                RETURN
        ENDIF

        !find positions
        pos_1 = findpos(solid_angles%grid_dims_r_vals,r)
        pos_2 = findpos(solid_angles%grid_dims_theta_vals,theta)

#if DEBUG == 1
        WRITE (6,'(A,ES14.6)') 'r: ',r
        WRITE (6,'(A,ES14.6)') 'theta: ',theta
        WRITE (6,'(A,I)') 'pos_1:',pos_1
        WRITE (6,'(A,I)') 'pos_2:',pos_2
#endif

        IF (pos_1 == -1 .OR. pos_2 == -1) THEN
                !outside the grid: evaluate the kernel directly
                detector_solid_angle = xmi_solid_angle_exact(&
                inputF%detector%detector_radius,&
                inputF%detector%collimator_radius,&
                inputF%geometry%collimator_height,&
                MERGE(1_C_INT, 0_C_INT, inputF%detector%collimator_present),&
                r, theta)
                rv=1
        ELSE
                !found! interpolate...
                detector_solid_angle =&
                bilinear_interpolation(solid_angles%solid_angles,&
                solid_angles%grid_dims_r_vals,&
                solid_angles%grid_dims_theta_vals,&
                r, theta, pos_1, pos_2)
                rv=0
        ENDIF

        RETURN
ENDFUNCTION xmi_get_solid_angle
ENDMODULE xmimsim_solid_angle
