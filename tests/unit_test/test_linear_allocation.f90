module test_linear_allocation_mod
  use fortutf
  implicit none
contains
  subroutine test_linear_allocation
    use optwf_control, only: method
    use sr_mod, only: mparm, mconf, mobs, izvzb
    use sr_mat_n, only: allocate_sr_mat_n, deallocate_sr_mat_n, elocal, sr_o, sr_ho, wtg, obs_tot
    use m_force_analytic, only: iforce_analy, force_o, allocate_force_mat_n, deallocate_force_mat_n
    use system, only: ncent_tot

    mparm = 4
    mconf = 10
    mobs = 10 + 6*mparm
    ncent_tot = 2
    method = 'linear'
    iforce_analy = 0
    izvzb = 0
    call tag_test("linear skips per-configuration storage")
    call allocate_sr_mat_n()
    call allocate_force_mat_n()
    call assert_false(allocated(sr_o))
    call assert_false(allocated(sr_ho))
    call assert_false(allocated(elocal))
    call assert_false(allocated(wtg))
    call assert_false(allocated(force_o))
    call assert_true(allocated(obs_tot))
    call deallocate_sr_mat_n()
    call deallocate_force_mat_n()

    call tag_test("mixed optimization and ZVZB retain sample storage")
    method = 'mix_n'
    iforce_analy = 1
    izvzb = 1
    call allocate_sr_mat_n()
    call allocate_force_mat_n()
    call assert_true(allocated(sr_o))
    call assert_true(allocated(sr_ho))
    call assert_true(allocated(elocal))
    call assert_true(allocated(wtg))
    call assert_true(allocated(force_o))
    call deallocate_sr_mat_n()
    call deallocate_force_mat_n()
  end subroutine test_linear_allocation
end module test_linear_allocation_mod
