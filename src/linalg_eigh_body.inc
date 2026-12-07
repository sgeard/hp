        ! The statements of eigh_real and eigh_complex (see linalg_eig_sm.f90).
        ! The including procedure declares a, w, v, stat, errmsg and the
        ! work of its own kind: h, vv, col, gamma, ph.
        integer                   :: n, j, k, p, q, sweep, code, pick
        logical                   :: need_v, rotated
        real(real64)              :: big, floor, g, zeta, t, c, sn, app, aqq
        real(real64), allocatable :: d(:)
        integer,      allocatable :: ord(:)

        n = size(a, 1)
        if (size(a, 2) /= n) then
            allocate(w(0))
            call report(stat, errmsg, linalg_err_shape, 'linalg_eigh: the matrix is not square')
            return
        end if
        allocate(d(n), source = zero)

        big = zero
        if (size(a) > 0) big = maxval(abs(a))
        if (any(a /= a) .or. big > huge(big)) then
            w = d
            call report(stat, errmsg, linalg_err_value, 'linalg_eigh: an entry is not finite')
            return
        end if

        ! V starts as the identity; with no rows when it is not wanted
        need_v = present(v)
        allocate(col(n))
        allocate(vv(merge(n, 0, need_v), n))
        vv = zero
        do j = 1, size(vv, 1)
            vv(j,j) = one
        end do

        code = linalg_ok
        if (big > zero) then
            ! The Hermitian part, scaled by the largest entry. floor is
            ! where an off-diagonal entry is below all notice.
            h = (a + transpose(cj(a))) / (2 * big)
            floor = epsilon(one)**2 * sqrt(sum(real(h * cj(h), real64)))
            sweeps: do sweep = 1, max_sweeps
                rotated = .false.
                do p = 1, n - 1
                    do q = p + 1, n
                        gamma = h(p,q)
                        g     = abs(gamma)
                        app   = real(h(p,p), real64)
                        aqq   = real(h(q,q), real64)
                        if (g <= floor) cycle
                        if (g <= epsilon(one) * sqrt(abs(app * aqq))) cycle
                        rotated = .true.
                        ! Column q turned by the phase of h(p,q) makes that
                        ! entry real; then the plane rotation that brings
                        ! it to zero, the smaller angle. Rows by the
                        ! conjugate of the same.
                        ph   = cj(gamma / g)
                        zeta = (aqq - app) / (2 * g)
                        t    = sign(one, zeta) / (abs(zeta) + sqrt(one + zeta * zeta))
                        c    = one / sqrt(one + t * t)
                        sn   = c * t
                        col    = h(:,q) * ph
                        h(:,q) = sn * h(:,p) + c * col
                        h(:,p) = c * h(:,p) - sn * col
                        col    = h(q,:) * cj(ph)
                        h(q,:) = sn * h(p,:) + c * col
                        h(p,:) = c * h(p,:) - sn * col
                        h(p,q) = zero
                        h(q,p) = zero
                        h(p,p) = real(h(p,p), real64)
                        h(q,q) = real(h(q,q), real64)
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
            do j = 1, n
                d(j) = real(h(j,j), real64)
            end do
        end if

        ! Largest first: an insertion sort of the column order
        allocate(ord(n))
        do j = 1, n
            pick = j
            place: do k = j, 2, -1
                if (d(ord(k-1)) >= d(j)) exit place
                ord(k) = ord(k-1)
                pick = k - 1
            end do place
            ord(pick) = j
        end do
        w = d(ord) * big

        if (need_v) then
            allocate(v(n,n))
            do j = 1, n
                col = vv(:,ord(j))
                pick = leading(abs(col))
                v(:,j) = col * (cj(col(pick)) / abs(col(pick)))
            end do
        end if

        if (code == linalg_ok) then
            call report(stat, errmsg, linalg_ok, '')
        else
            call report(stat, errmsg, code, 'linalg_eigh: no convergence')
        end if
