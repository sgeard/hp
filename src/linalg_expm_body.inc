        ! The statements of expm_real and expm_complex (see
        ! linalg_expm_sm.f90). The including procedure declares a, e, stat,
        ! errmsg and the work of its own kind: x, x2, x4, x6, u, v, vh,
        ! row, piv.
        integer                   :: n, i, j, k, squarings, code
        real(real64)              :: anorm, big
        real(real64), allocatable :: w(:)

        n = size(a, 1)
        if (size(a, 2) /= n) then
            allocate(e(0,0))
            call report(stat, errmsg, linalg_err_shape, 'linalg_expm: the matrix is not square')
            return
        end if
        allocate(e(n,n))
        e = zero
        big = zero
        if (n > 0) big = maxval(abs(a))
        if (any(a /= a) .or. big > huge(big)) then
            call report(stat, errmsg, linalg_err_value, 'linalg_expm: an entry is not finite')
            return
        end if

        if (all(a == transpose(cj(a)))) then
            ! Symmetric or Hermitian: V exp(w) V^H, which keeps the symmetry
            call linalg_eigh(a, w, vh, code)
            if (code /= linalg_ok) then
                call report(stat, errmsg, code, 'linalg_expm: no convergence')
                return
            end if
            x = vh
            do j = 1, n
                x(:,j) = vh(:,j) * exp(w(j))
            end do
            e = matmul(x, transpose(cj(vh)))
        else
            ! Halved until the 1-norm is within the reach of the
            ! approximant
            anorm = maxval([(sum(abs(a(:,j))), j = 1, n)])
            if (.not. anorm <= huge(anorm)) then
                ! The norm itself overflows: exponent() of it would ask for
                ! about 2**31 squarings
                call report(stat, errmsg, linalg_err_range, 'linalg_expm: the result is out of range')
                return
            end if
            squarings = 0
            if (anorm > theta13) squarings = exponent(anorm / theta13)
            x  = a * two**(-squarings)
            x2 = matmul(x, x)
            x4 = matmul(x2, x2)
            x6 = matmul(x4, x2)
            ! Odd powers in u, even in v: exp(x) ~ (v - u)^-1 (v + u)
            u = matmul(x6, pade(14) * x6 + pade(12) * x4 + pade(10) * x2) &
                + pade(8) * x6 + pade(6) * x4 + pade(4) * x2
            v = matmul(x6, pade(13) * x6 + pade(11) * x4 + pade(9) * x2) &
                + pade(7) * x6 + pade(5) * x4 + pade(3) * x2
            do j = 1, n
                u(j,j) = u(j,j) + pade(2)
                v(j,j) = v(j,j) + pade(1)
            end do
            u = matmul(x, u)
            e = v + u
            v = v - u
            ! (v - u) e = (v + u) by elimination with partial pivoting;
            ! v - u is well conditioned at this norm
            allocate(row(n))
            do k = 1, n
                i = k - 1 + maxloc(abs(v(k:n,k)), dim = 1)
                if (i /= k) then
                    row = v(k,:)
                    v(k,:) = v(i,:)
                    v(i,:) = row
                    row = e(k,:)
                    e(k,:) = e(i,:)
                    e(i,:) = row
                end if
                do i = k + 1, n
                    if (v(i,k) == zero) cycle
                    piv = v(i,k) / v(k,k)
                    v(i,k+1:n) = v(i,k+1:n) - piv * v(k,k+1:n)
                    e(i,:)     = e(i,:) - piv * e(k,:)
                end do
            end do
            do k = n, 1, -1
                do i = k + 1, n
                    e(k,:) = e(k,:) - v(k,i) * e(i,:)
                end do
                e(k,:) = e(k,:) / v(k,k)
            end do
            do k = 1, squarings
                e = matmul(e, e)
            end do
        end if

        if (any(e /= e) .or. any(abs(e) > huge(big))) then
            call report(stat, errmsg, linalg_err_range, 'linalg_expm: the result is out of range')
        else
            call report(stat, errmsg, linalg_ok, '')
        end if
