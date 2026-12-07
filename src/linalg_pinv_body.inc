        ! The statements of pinv_real and pinv_complex (see linalg_svd_sm.f90).
        ! The including procedure declares a, x, rank, stat, errmsg, rcond
        ! and u, v of its own kind.
        real(real64), allocatable :: s(:)
        integer                   :: j, k, code

        call linalg_svd(a, s, u, v, code, errmsg)
        if (present(stat)) stat = code
        if (code /= linalg_ok) then
            allocate(x(size(a, 2), size(a, 1)))
            x = zero
            if (present(rank)) rank = -1
            return
        end if

        k = linalg_svd_rank(s, size(a, 1), size(a, 2), rcond)
        do j = 1, k
            v(:,j) = v(:,j) / s(j)
        end do
        x = matmul(v(:,1:k), transpose(cj(u(:,1:k))))
        if (present(rank)) rank = k
