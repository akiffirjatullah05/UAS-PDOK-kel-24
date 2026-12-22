!  Akif Firjatullah Putra Althia (12925070)
!  Aditya Wahyu Herlambang (12925064)

program fishing_ground_hsi
    implicit none

    ! ============================================================
    ! PARAMETER GRID (Ubah nx, ny sesuai ukuran data input)
    ! ============================================================
    integer, parameter :: nx = 10, ny = 10
    real, parameter    :: dx = 0.083, dy = 0.083
    real, parameter    :: land_val = -999.0

    
    ! DEKLARASI VARIABEL
   
    real :: sst(nx, ny), chl(nx, ny), ssha(nx, ny)
    real :: grad_sst(nx, ny)
    real :: si_sst, si_chl, si_front, si_ssha, hsi
    real :: dtx, dty
    integer :: i, j, jml_sangat, jml_sedang, jml_rendah, jml_darat
    character(len=20) :: status

    jml_sangat = 0
    jml_sedang = 0
    jml_rendah = 0
    jml_darat  = 0

  
    ! 1. BACA DATA INPUT
   
    open(10, file='sst.txt',  status='old')
    open(11, file='chl.txt',  status='old')
    open(12, file='ssha.txt', status='old')

    do i = 1, nx
        read(10, *) (sst(i, j),  j = 1, ny)
        read(11, *) (chl(i, j),  j = 1, ny)
        read(12, *) (ssha(i, j), j = 1, ny)
    end do

    close(10)
    close(11)
    close(12)

    
    ! 2. HITUNG GRADIEN SUHU / THERMAL FRONT (BEDA TENGAH)
  
    grad_sst = land_val

    do i = 2, nx - 1
        do j = 2, ny - 1
            if (sst(i,j)   /= land_val .and. &
                sst(i+1,j) /= land_val .and. &
                sst(i-1,j) /= land_val .and. &
                sst(i,j+1) /= land_val .and. &
                sst(i,j-1) /= land_val) then

                dtx = (sst(i, j+1) - sst(i, j-1)) / (2.0 * dx)
                dty = (sst(i+1, j) - sst(i-1, j)) / (2.0 * dy)
                grad_sst(i, j) = sqrt(dtx**2 + dty**2)
            end if
        end do
    end do

    
    ! 3. HITUNG HSI & SIMPAN KE FILE CSV
  
    open(20, file='hasil_fishing_ground.csv', status='replace')
    write(20, '(A)') 'Baris,Kolom,SST,Chl_a,SSHA,Thermal_Front,HSI,Status_Potensi'

    do i = 1, nx
        do j = 1, ny

            ! Lewati daratan atau titik batas tepi grid
            if (sst(i,j)      == land_val .or. &
                chl(i,j)      == land_val .or. &
                ssha(i,j)     == land_val .or. &
                grad_sst(i,j) == land_val) then

                jml_darat = jml_darat + 1
                write(20, 100) i, j, sst(i,j), chl(i,j), ssha(i,j), &
                               -999.0, -999.0, 'DARATAN/BATAS'
                cycle
            end if

            ! --- Suitability Index (SI) SST (Optimal 26 - 29 C) ---
            if (sst(i,j) >= 26.0 .and. sst(i,j) <= 29.0) then
                si_sst = 1.0
            else if (sst(i,j) > 24.0 .and. sst(i,j) < 26.0) then
                si_sst = (sst(i,j) - 24.0) / 2.0
            else if (sst(i,j) > 29.0 .and. sst(i,j) < 31.0) then
                si_sst = (31.0 - sst(i,j)) / 2.0
            else
                si_sst = 0.0
            end if

            ! --- Suitability Index (SI) Klorofil-a (Optimal >= 0.5) ---
            if (chl(i,j) >= 0.5) then
                si_chl = 1.0
            else if (chl(i,j) >= 0.1) then
                si_chl = (chl(i,j) - 0.1) / 0.4
            else
                si_chl = 0.0
            end if

            ! --- Suitability Index (SI) Thermal Front (Optimal >= 0.5) ---
            if (grad_sst(i,j) >= 0.5) then
                si_front = 1.0
            else if (grad_sst(i,j) >= 0.1) then
                si_front = (grad_sst(i,j) - 0.1) / 0.4
            else
                si_front = 0.0
            end if

            ! --- Suitability Index (SI) SSHA (Optimal -0.15 s/d 0.05) ---
            if (ssha(i,j) >= -0.15 .and. ssha(i,j) <= 0.05) then
                si_ssha = 1.0
            else if (ssha(i,j) > 0.05 .and. ssha(i,j) <= 0.25) then
                si_ssha = (0.25 - ssha(i,j)) / 0.20
            else if (ssha(i,j) >= -0.35 .and. ssha(i,j) < -0.15) then
                si_ssha = (ssha(i,j) + 0.35) / 0.20
            else
                si_ssha = 0.0
            end if

            ! --- Hitung HSI (Rata-rata Geometrik) ---
            hsi = (si_sst * si_chl * si_front * si_ssha)**0.25

            ! --- Klasifikasi Potensi Ikan ---
            if (hsi >= 0.70) then
                status = 'SANGAT POTENSIAL'
                jml_sangat = jml_sangat + 1
            else if (hsi >= 0.40) then
                status = 'SEDANG'
                jml_sedang = jml_sedang + 1
            else
                status = 'RENDAH'
                jml_rendah = jml_rendah + 1
            end if

            write(20, 100) i, j, sst(i,j), chl(i,j), ssha(i,j), &
                           grad_sst(i,j), hsi, trim(status)
        end do
    end do

    close(20)

   
    ! 4. RINGKASAN DI LAYAR TERMINAL
   
    print *, '=========================================='
    print *, '  ANALISIS FISHING GROUND (HSI) SELESAI'
    print *, '=========================================='
    print *, 'Total Grid          : ', nx * ny
    print *, 'Sangat Potensial    : ', jml_sangat
    print *, 'Potensi Sedang      : ', jml_sedang
    print *, 'Potensi Rendah      : ', jml_rendah
    print *, 'Daratan / Batas     : ', jml_darat
    print *, 'Output tersimpan di : hasil_fishing_ground.csv'
    print *, '=========================================='

100 format(I4,',',I4,',',F9.2,',',F10.3,',',F10.3,',',F10.3,',',F10.3,',',A)

end program fishing_ground_hsi