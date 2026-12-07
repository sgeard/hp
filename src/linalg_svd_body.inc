        ! The statements of svd_real and svd_complex (see linalg_svd_sm.f90).
        ! The including procedure declares a, s, u, v, stat, errmsg and the
        ! work of its own kind: w, vv, uu, col, gamma, ph.
        integer                   :: mm, nn, j, k, p, q, sweep, code, pick
        logical                   :: wide, need_u, need_v, rotated
        real(real64)              :: big, floor2, alpha, beta, g, zeta, t, c, sn
        real(real64), allocatable :: sv(:), left(:)
        integer,      allocatable :: ord(:)

        ! Tall or square as it stands; a wide matrix by its conjugate
        ! transpose, whose U and V are the other way about
        wide = size(a, 1) < size(a, 2)
        if (wide) then
            w = transpose(cj(a))
            need_u = present(v)
            need_v = present(u)
        else
            w = a
            need_u = present(u)
            need_v = present(v)
        end if
        mm = size(w, 1)
        nn = size(w, 2)
        allocate(sv(nn), source = zero)

        big = zero
        if (size(a) > 0) big = maxval(abs(a))
        if (any(a /= a) .or. big > huge(big)) then
            s = sv
            call report(stat, errmsg, linalg_err_value, 'linalg_svd: an entry is not finite')
            return
        end if

        ! V starts as the identity; with no rows when it is not wanted
        allocate(col(mm))
        allocate(vv(merge(nn, 0, need_v), nn))
        vv = zero
        do j = 1, size(vv, 1)
            vv(j,j) = one
        end do

        ! Scaled by the largest entry, so that no sum of squares overflows
        code = linalg_ok
        floor2 = zero
        if (big > zero) then
            w = w / big
            ! A column shorter than rounding in the whole matrix is noise:
            ! it has no direction to make orthogonal, and rotating against
            ! it would never settle. floor2 is that length, squared; the
            ! sum of squares it is taken from is unchanged by the rotations.
            floor2 = zero
            do j = 1, nn
                floor2 = floor2 + real(dot_product(w(:,j), w(:,j)), real64)
            end do
            floor2 = floor2 * epsilon(one)**2
            sweeps: do sweep = 1, max_sweeps
                rotated = .false.
                do p = 1, nn - 1
                    do q = p + 1, nn
                        alpha = real(dot_product(w(:,p), w(:,p)), real64)
                        beta  = real(dot_product(w(:,q), w(:,q)), real64)
                        if (alpha <= floor2 .or. beta <= floor2) cycle
                        gamma = dot_product(w(:,p), w(:,q))
                        g = abs(gamma)
                        if (g <= epsilon(one) * sqrt(alpha * beta)) cycle
                        rotated = .true.
                        ! Column q turned by the phase of gamma has a real
                        ! product g with column p; then the plane rotation
                        ! that makes the two orthogonal, the smaller angle
                        ph   = cj(gamma / g)
                        zeta = (beta - alpha) / (2 * g)
                        t    = sign(one, zeta) / (abs(zeta) + sqrt(one + zeta * zeta))
                        c    = one / sqrt(one + t * t)
                        sn   = c * t
                        col    = w(:,q) * ph
                        w(:,q) = sn * w(:,p) + c * col
                        w(:,p) = c * w(:,p) - sn * col
                        if (need_v) then
                            col     = vv(:,q) * ph
                            vv(:,q) = sn * vv(:,p) + c * col
                            vv(:,p) = c * vv(:,p) - sn * col
                        end if
                    end do
                end do
                if (.not. rotated) exit sweeps
            end do sweeps
            if (rotated) code = linalg_err_converge
            do j = 1, nn
                sv(j) = sqrt(real(dot_product(w(:,j), w(:,j)), real64))
            end do
        end if

        ! Largest first: an insertion sort of the column order
        allocate(ord(nn))
        do j = 1, nn
            pick = j
            place: do k = j, 2, -1
                if (sv(ord(k-1)) >= sv(j)) exit place
                ord(k) = ord(k-1)
                pick = k - 1
            end do place
            ord(pick) = j
        end do
        s = sv(ord) * big

        ! U: the columns normalised. A column of no length, or of noise, is
        ! replaced by the unit vector least covered so far, made orthogonal
        ! to the columns before it (twice, for the rounding of the first
        ! pass). Its singular value stays as it was found, at rounding level.
        if (need_u) then
            allocate(uu(mm,nn))
            allocate(left(mm))
            do j = 1, nn
                if (sv(ord(j))**2 > floor2) then
                    uu(:,j) = w(:,ord(j)) / sv(ord(j))
                else
                    left = one
                    do k = 1, j - 1
                        left = left - real(uu(:,k) * cj(uu(:,k)), real64)
                    end do
                    pick = maxloc(left, dim = 1)
                    col = [(zero, k = 1, mm)]
                    col(pick) = one
                    do p = 1, 2
                        do k = 1, j - 1
                            col = col - uu(:,k) * dot_product(uu(:,k), col)
                        end do
                    end do
                    uu(:,j) = col / sqrt(real(dot_product(col, col), real64))
                end if
            end do
        end if

        if (wide) then
            if (present(u)) u = vv(:,ord)
            if (present(v)) call move_alloc(uu, v)
        else
            if (present(u)) call move_alloc(uu, u)
            if (present(v)) v = vv(:,ord)
        end if

        if (code == linalg_ok) then
            call report(stat, errmsg, linalg_ok, '')
        else
            call report(stat, errmsg, code, 'linalg_svd: no convergence')
        end if
