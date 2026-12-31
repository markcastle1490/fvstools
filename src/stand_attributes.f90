subroutine ba (dbh, expf, ht, species, dmin, dmax, hmin, hmax, &
ntree, ba_) bind(c, name = "ba_c")
use constants
implicit none

!###############################################################################
!This subroutine calculates a basal area per acre given input vectors containing
!diameter at breast height and expansion factor values. This attribute can be 
!calculated for user defined size ranges and for select species.
!###############################################################################

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: ba_
real(c_double) :: dbh_, expf_, ht_
integer(c_int) :: i, species_

!intialize ba_ to 0
ba_ = 0.0_c_double

!Do the basal area calculation
do i = 1, ntree, 1

    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
    ht_ >= hmin .and. ht_ < hmax .and. &
    species_ == 1) then
      ba_ = ba_ + (dbh_*dbh_ * expf_ * f_con)
    end if

end do
end subroutine ba

!###############################################################################
!This subroutine calculates trees per acre given input vectors containing 
!diameter at breast height and expansion factor values. This attribute can be 
!calculated for user defined size ranges and for select species.
!###############################################################################

subroutine tpa (dbh, expf, ht, species, dmin, dmax, hmin, hmax, & 
ntree, tpa_) bind(c, name = "tpa_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: tpa_
real(c_double) :: dbh_, expf_, ht_
integer(c_int) :: i, species_

!intialize tpa_ to 0
tpa_ = 0.0_c_double

!Do the basal area calculation
do i = 1, ntree, 1

    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
    ht_ >= hmin .and. ht_ < hmax .and. &
    species_ == 1) then
      tpa_ = tpa_ + expf_
    end if

end do
end subroutine tpa

!###############################################################################
!This subroutine calculates quadratic mean diameter given input vectors 
!containing diameter at breast height and expansion factor values. This 
!attribute can be calculated for user defined size ranges and for select 
!species.
!###############################################################################

subroutine qmd (dbh, expf, ht, species, dmin, dmax, hmin, hmax, & 
ntree, qmd_) bind(c, name = "qmd_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: qmd_
real(c_double) :: dbh_, expf_, ht_,  tpa_, dbhsq
integer(c_int) :: i, species_

!initialize variables
tpa_ = 0.0_c_double
dbhsq = 0.0_c_double
qmd_ = 0.0_c_double

!Determine trees to include in QMD calculation
do i = 1, ntree, 1

    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle
    
    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
    ht_ >= hmin .and. ht_ < hmax .and. &
    species_ == 1) then
      dbhsq = dbhsq + dbh_*dbh_ * expf_
      tpa_ = tpa_ + expf_
    end if

end do

! Calculate QMD if TPA is greater than 0
if (tpa_ > 0.0_c_double) qmd_ = sqrt(dbhsq / tpa_)

end subroutine qmd

!###############################################################################
!This subroutine calculates generalized mean diameter (Reineke diameter) given 
!input vectors containing diameter at breast height and expansion factor values.
!This attribute can be calculated for user defined size ranges and for select 
!species.
!###############################################################################

subroutine gmd (dbh, expf, ht, species, dmin, dmax, hmin, hmax, & 
ntree, gmd_) bind(c, name = "gmd_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: gmd_
real(c_double) :: dbh_, expf_, ht_, tpa_, gmd_sum
integer(c_int) :: i, species_

!initialize variables
tpa_ = 0.0_c_double
gmd_sum = 0.0_c_double
gmd_ = 0.0_c_double

!Determine trees to include in GMD calculation
do i = 1, ntree, 1

    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle
    
    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
    ht_ >= hmin .and. ht_ < hmax .and. &
    species_ == 1) then
      gmd_sum = gmd_sum + dbh_**r_slope * expf_
      tpa_ = tpa_ + expf_
    end if

end do

! Calculate GMD if TPA is greater than 0
if (tpa_ > 0.0_c_double) gmd_ = (gmd_sum / tpa_)**(1.0_c_double / r_slope)

end subroutine gmd

!###############################################################################
!This subroutine calculates Lorey diameter (basal area weighted diameter) given
!input vectors containing diameter at breast height and expansion factor values.
!This attribute can be calculated for user defined size ranges and for select 
!species.
!###############################################################################

subroutine lorey_dia (dbh, expf, ht, species, dmin, dmax, hmin, &
hmax, ntree, lorey_dia_) bind(c, name = "lorey_dia_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: lorey_dia_
real(c_double) :: dbh_, expf_, ht_, tpa_, dbh_sum, ba_, ba_tree
integer(c_int) :: i, species_

!initialize variables
tpa_ = 0.0_c_double
dbh_sum = 0.0_c_double
lorey_dia_ = 0.0_c_double
ba_ = 0.0_c_double

!Determine trees to include in Lorey dia calculation
do i = 1, ntree, 1

    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle
    
    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
    ht_ >= hmin .and. ht_ < hmax .and. &
    species_ == 1) then
      ba_tree = dbh_*dbh_ * expf_ * f_con
      dbh_sum = dbh_sum + dbh_* ba_tree
      ba_ = ba_ + ba_tree
    end if

end do

! Calculate Lorey dia if A is greater than 0
if (ba_ > 0.0_c_double) lorey_dia_ = (dbh_sum / ba_)

end subroutine lorey_dia

!###############################################################################
!This function is used to calculate QMD, GMD (reinekes diameter) or average 
!diameter weighted by TPA for the largest trees by DBH within a specified 
!percentage of TPA or an explicit TPA value. This value is calculated from a set
!of input vectors containing DBH values and expansion factors.
!###############################################################################

subroutine top_dia(dbh, sorted_idx, expf, top_tpa, top_per, dia_type, ntree,  &
top_dia_) bind(c, name = "top_dia_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, sorted_idx(ntree), dia_type
real(c_double), intent(in) :: dbh(ntree), expf(ntree)
real(c_double), intent(in) :: top_tpa, top_per
real(c_double), intent(out) :: top_dia_
real(c_double) :: dbh_, expf_, tpa_, top, tpa_sum, dbh_sum, ba_sum
real(c_double) :: expf_temp, top_tpa_, top_per_
integer(c_int) :: i, idx
logical :: top_exceed

!Initialize variables
top_dia_ = 0.0_c_double
tpa_ = 0.0_c_double
tpa_sum = 0.0_c_double
dbh_sum = 0.0_c_double
ba_sum = 0.0_c_double
expf_temp = 0.0_c_double
top_exceed = .false.
top_tpa_ = top_tpa
top_per_ = top_per

!Do checks on top_tpa and top_per
if(top_tpa_ < 0.0_c_double) top_tpa_ = 40.0_c_double
if (top_per_ < 0.0_c_double .or. top_per_ > 100.0_c_double) top_per_ = 0.0_c_double

!Calculate TPA for stand
do i = 1, ntree, 1
    if (ieee_is_nan(dbh(i)) .or. ieee_is_nan(expf(i))) cycle
    tpa_ = tpa_ + expf(i)
end do

!Do top diameter calculation if tpa_ > 0
if(tpa_ > 0.0_c_double) then

    ! Define target "top" TPA
    if (top_per_ > 0.0_c_double) then
        top = tpa_ * (top_per_ / 100.0_c_double)
    else
        top = top_tpa_    
    end if

    ! Constrain target top TPA to not exceed total stand TPA
    if (top > tpa_) top = tpa_

    !Determine trees to included in top diameter
    do i = 1, ntree, 1

        idx = sorted_idx(i)
        dbh_ = dbh(idx)
        expf_ = expf(idx)

        !Skip tree record if needed
        if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_)) cycle

        !Calculate how much TPA to take from this tree
        if (tpa_sum + expf_ >= top) then
            expf_temp = top - tpa_sum
            tpa_sum = top
            top_exceed = .true. 
        else
            expf_temp = expf_
            tpa_sum = tpa_sum + expf_temp
        end if

        !Update dbh_sum based on dia_type
        select case (dia_type)
        case(1)
            dbh_sum = dbh_sum + dbh_*dbh_ * expf_temp
        case(2)
            dbh_sum = dbh_sum + dbh_ * expf_temp
        case(3)
            dbh_sum = dbh_sum + dbh_**r_slope * expf_temp
        case default
            dbh_sum = dbh_sum + dbh_ * dbh_ * dbh_ * expf_temp
            ba_sum = ba_sum + dbh_ * dbh_ * expf_temp
        end select

        !Break if top value has been exceeded
        if(top_exceed) exit

    end do
end if

!Calculate top diameter if tpa_sum > 0
if(tpa_sum > 0.0_c_double) then
    select case(dia_type)
    case(1)
        top_dia_ = sqrt(dbh_sum / tpa_sum)
    case(2)
        top_dia_ = dbh_sum / tpa_sum
    case(3)
        top_dia_ = (dbh_sum / tpa_sum)**(1.0_c_double / r_slope)
    case default
        if(ba_sum > 0.0_c_double) top_dia_ = dbh_sum / ba_sum
    end select
end if

end subroutine top_dia

!###############################################################################
!This subroutine calculates Reinekes stand density index using the methodology 
!proposed by Stage 1968 from Section 7.3.2.1 of EFVS using input vectors 
!containing DBH and expansion factors. This attribute can be calculated for user
!defined size ranges and for select species.
!###############################################################################

subroutine rsdi_stage (dbh, expf, ht, species, dmin, dmax, hmin, &
hmax, ntree, rsdi_) bind(c, name = "rsdi_stage_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: rsdi_
real(c_double) :: dbh_, expf_, ht_, tpa_, dbhsq, a, b
integer(c_int) :: i, species_

!intialize variables
rsdi_ = 0.0_c_double
tpa_ = 0.0_c_double
dbhsq = 0.0_c_double

!Calculate tpa, dbhsq, and qmd for all trees
do i = 1, ntree, 1
    if (ieee_is_nan(dbh(i)) .or. ieee_is_nan(expf(i))) cycle
    tpa_ = tpa_ + expf(i)
    dbhsq = dbhsq + dbh(i)*dbh(i) * expf(i)
end do

!Do RSDI calculation if tpa_ > 0
if(tpa_ > 0.0_c_double) then

    !Initialize a and b parameters
    a = 10.0_c_double**(-r_slope) * (1 - (r_slope/2)) * (dbhsq/tpa_)**(r_slope/2)
    b = 10.0_c_double**(-r_slope) * (r_slope/2) * (dbhsq/tpa_)**(r_slope/2 - 1)

    !Determine trees to include in RSDI calculation
    do i = 1, ntree, 1

        dbh_ = dbh(i)
        expf_ = expf(i)
        ht_ = ht(i)
        species_ = species(i)

        !Determine if tree should be skipped in calculation
        if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle

        if(dbh_ >= dmin .and. dbh_ < dmax .and. &
        ht_ >= hmin .and. ht_ < hmax .and. &
        species_ == 1) then
          rsdi_ = rsdi_ + (a * expf_ + b * dbh_*dbh_ * expf_)
        endif

    end do
end if

end subroutine rsdi_stage

!###############################################################################
!This subroutine calculates stand density index using Zeide's method given input
!vectors containing diameter at breast height and expansion factor values. This 
!attribute can be calculated for user defined size ranges and for select 
!species.
!###############################################################################

subroutine zsdi (dbh, expf, ht, species, dmin, dmax, hmin, &
hmax, ntree, zsdi_) bind(c, name = "zsdi_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: zsdi_
real(c_double) :: dbh_, expf_, ht_
integer(c_int) :: i, species_

!initialize variables
zsdi_ = 0.0_c_double

!Determine trees to include in ZSDI calculation
do i = 1, ntree, 1

    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then
        zsdi_ = zsdi_ + ((dbh_ / 10.0_c_double)**r_slope * expf_)
      endif

end do

end subroutine zsdi

!###############################################################################
!This subroutine calculates percent canopy cover corrected for overlap given 
!input vectors containing crown width and expansion factor values. This 
!attribute can be calculated for user defined size ranges and for select species.
!###############################################################################

subroutine cc (crwidth, dbh, expf, ht, species, dmin, dmax, & 
hmin, hmax, ntree, cc_) bind(c, name = "cc_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: crwidth(ntree), dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: cc_
real(c_double) :: crwidth_, dbh_, expf_, ht_
integer(c_int) :: i, species_

!initialize variables
cc_ = 0.0_c_double

!Determine trees to include in CC calculation
do i = 1, ntree, 1

    crwidth_ = crwidth(i)
    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(crwidth_) .or. ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. &
     ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then
        cc_ = cc_ + ((crwidth_/2.0_c_double)**2.0_c_double * &
        (expf_/43560.0_c_double) * pi * 100.0_c_double)
      endif

end do

!Correct CC for overlap
cc_ = correct_cc(cc_)

contains

    !###########################################################################
    !This function takes in an uncorrected percent canopy cover value and returns a 
    !corrected value using the relationship described on page 2 of Crookston, 
    !Nicholas L.; Stage, Albert R. 1999. Percent canopy cover and stand structure 
    !statistics from the Forest Vegetation Simulator. Gen. Tech. Rep. RMRS-GTR-24.
    !Ogden, UT: U. S. Department of Agriculture, Forest Service, Rocky Mountain 
    !Research Station. 11 p.
    !###########################################################################
    real(c_double) function correct_cc (cc)
    implicit none

    !Arguments
    real(c_double), intent(in) :: cc

    !Correct CC (Crookston & Stage 1999 overlap model)
    correct_cc = 100.0_c_double * (1.0_c_double - exp(-0.01_c_double * cc))

    end function correct_cc

end subroutine cc

!###############################################################################
!This subroutine calculates Lorey height using input vectors containing DBH,
!total tree height and expansion factors. This attribute can be calculated for
!user defined size ranges and for select species.
!###############################################################################

subroutine lorey_ht(dbh, expf, ht, species, dmin, dmax, hmin, &
hmax, ntree, lorey_ht_) bind(c, name = "lorey_ht_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), expf(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: lorey_ht_
real(c_double) :: dbh_, expf_, ht_, ba_, ba_tree, ba_sum
integer(c_int) :: i, species_

!Initialize variables
lorey_ht_ = 0.0_c_double
ba_ = 0.0_c_double
ba_sum = 0.0_c_double

!Determine trees to include in Lorey Height calculation
do i = 1, ntree, 1

    dbh_ = dbh(i)
    expf_ = expf(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then
        ba_tree = dbh_*dbh_ * expf_ * f_con
        ba_sum = ba_sum + ba_tree * ht_
        ba_ = ba_ + ba_tree
    endif

end do

!Calculate lorey height if ba_ > 0
if(ba_ > 0.0_c_double) lorey_ht_ = ba_sum / ba_

end subroutine lorey_ht

!###############################################################################
!This subroutine calculates top height using input vectors containing DBH,
!total tree height and expansion factors. This attribute can be calculated for
!user defined size ranges and for select species.
!###############################################################################

subroutine top_ht(dbh, sorted_idx, expf, ht, top_tpa, top_per, ht_type, ntree, &
    top_ht_) bind(c, name = "top_ht_c")
use constants 
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, sorted_idx(ntree), ht_type
real(c_double), intent(in) :: expf(ntree), ht(ntree), dbh(ntree)
real(c_double), intent(in) :: top_tpa, top_per
real(c_double), intent(out) :: top_ht_
real(c_double) :: expf_, ht_, tpa_, top, tpa_sum, ht_sum, expf_temp, ba_sum
real(c_double) :: top_tpa_, top_per_, dbh_
integer(c_int) :: i, idx
logical :: top_exceed

!Initialize variables
top_ht_ = 0.0_c_double
tpa_ = 0.0_c_double
tpa_sum = 0.0_c_double
ht_sum = 0.0_c_double
ba_sum = 0.0_c_double
top_exceed = .false.
top_tpa_ = top_tpa
top_per_ = top_per

!Do checks on top_tpa and top_per
if(top_tpa_ < 0.0_c_double) top_tpa_ = 40.0_c_double
if (top_per_ < 0.0_c_double .or. top_per_ > 100.0_c_double) top_per_ = 0.0_c_double

!Calculate tpa of stand
do i = 1, ntree, 1
    if (ieee_is_nan(ht(i)) .or. ieee_is_nan(expf(i)) .or. &
    ieee_is_nan(dbh(i))) cycle
    tpa_ = tpa_ + expf(i)
end do

!Do top height calculation if tpa > 0
if(tpa_ > 0.0_c_double) then

    ! Define target "top" TPA.
    if (top_per_ > 0.0_c_double) then
        top = tpa_ * (top_per_ / 100.0_c_double)
    else
        top = top_tpa_    
    end if

    !Constrain target top TPA to not exceed total stand TPA
    if (top > tpa_) top = tpa_

    !Determine trees to include in Top Height calculation
    do i = 1, ntree, 1

        idx = sorted_idx(i)
        expf_ = expf(idx)
        ht_ = ht(idx)
        dbh_ = dbh(idx)

        if (ieee_is_nan(expf_) .or. ieee_is_nan(ht_) .or. &
        ieee_is_nan(dbh_)) cycle

        !Calculate how much TPA to take from this tree and update tpa_sum
        if (tpa_sum + expf_ >= top) then
            expf_temp = top - tpa_sum
            tpa_sum = top
            top_exceed = .true.
        else
            expf_temp = expf_
            tpa_sum = tpa_sum + expf_temp
        end if

        !Update ht_sum
        select case(ht_type)
        case(1)
            ht_sum = ht_sum + (ht_ * expf_temp)
        case default
            ht_sum = ht_sum + (ht_ * dbh_ * dbh_ * expf_temp)
            ba_sum = ba_sum + (dbh_ * dbh_ * expf_temp)
        end select

        if (top_exceed) exit

    end do

    !Calculate top height if tpa_sum > 0
    if(tpa_sum > 0.0_c_double) then
        select case(ht_type)
        case(1)
            top_ht_ = ht_sum / tpa_sum
        case default
            if(ba_sum > 0.0_c_double) top_ht_ = ht_sum / ba_sum
        end select
    end if

end if

end subroutine top_ht

!###############################################################################
!This subroutine calculates basal area in trees larger than subject tree using 
!input vectors containing DBH and expansion factors. 
!###############################################################################

subroutine bal(dbh, sorted_idx, expf, ties, ntree, bal_arr) bind(c, name = "bal_c")
use constants
implicit none 

integer(c_int), intent(in) :: ntree, sorted_idx(ntree), ties
real(c_double), intent(in) :: dbh(ntree), expf(ntree)
real(c_double), intent(out) :: bal_arr(ntree)
real(c_double) :: dbh_, expf_, temp_dbh, temp_bal, bal_sum, ba_tree
integer(c_int) :: i, idx
logical :: have_previous

!Initialize variables
bal_arr = 0.0_c_double
bal_sum  = 0.0_c_double
temp_bal = 0.0_c_double
temp_dbh = 0.0_c_double
ba_tree = 0.0_c_double
have_previous = .false.

!Branch to determine calculation method
select case(ties)

!Handle ties in DBH values (Trees with same DBH get same BAL)
case(1) 
    do i = 1, ntree, 1
        idx = sorted_idx(i)
        dbh_ = dbh(idx)
        expf_ = expf(idx)
        if (ieee_is_nan(expf_) .or. ieee_is_nan(dbh_)) then
            bal_arr(idx) = dbh_ + expf_
            cycle
        end if

        !Calculate ba of tree
        ba_tree = dbh_*dbh_ * expf_ * f_con

        !For the first tree or a new diameter group, store the diameter
        !and cumulative basal area of strictly larger trees.
        if (.not. have_previous .or. dbh_ /= temp_dbh) then
            temp_dbh = dbh_
            temp_bal = bal_sum
            have_previous = .true.
        end if

        !All trees in this diameter group receive the same BAL.
        bal_arr(idx) = temp_bal
        bal_sum = bal_sum + ba_tree
  
    end do    

!Ignore ties (all trees get different BAL)
case default 
    do i = 1, ntree, 1
        idx = sorted_idx(i)
        dbh_ = dbh(idx)
        expf_ = expf(idx)
        if (ieee_is_nan(expf_) .or. ieee_is_nan(dbh_)) then
            bal_arr(idx) = dbh_ + expf_
            cycle
        end if
        ba_tree = dbh_*dbh_ * expf_ * f_con
        
        bal_arr(idx) = bal_sum
        bal_sum = bal_sum + ba_tree
    end do

end select

end subroutine bal

!###############################################################################
!This function sums and expands an input numeric attribute to a per unit area
!basis using numeric vectors containing diameter, attribute of interest, and 
!expansion factors. The numeric attribute could be a tree-level volume, 
!biomass, carbon, etc. This attribute can be calculated for user defined size 
!ranges and for select species.
!###############################################################################

subroutine expand_attr(attr, expf, dbh, ht, species, dmin, dmax, hmin, &
hmax, ntree, expand_attr_) bind(c, name = "expand_attr_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), ht(ntree), attr(ntree), expf(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: expand_attr_
real(c_double) :: dbh_, expf_, ht_, attr_
integer(c_int) :: i, species_

!Initialize variables
expand_attr_ = 0.0_c_double

!Determine trees to include in attribute sum
do i = 1, ntree, 1

    attr_ = attr(i)
    expf_ = expf(i)
    dbh_ = dbh(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(attr_) .or. ieee_is_nan(dbh_) .or. ieee_is_nan(expf_) .or. &
     ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then
        expand_attr_ = expand_attr_ + (attr_ * expf_)
    end if

end do

end subroutine expand_attr

!###############################################################################
! This function is used to calculate the arithmetic or weighted mean (average) 
! of an attribute. The weighted mean will only be calculated if weights are 
! provided as an input argument. These mean values can be calculated within 
! custom size ranges and for select species.
!###############################################################################

subroutine mean_attr(attr, weight, dbh, ht, species, dmin, dmax, hmin, &
hmax, ntree, mean_attr_) bind(c, name = "mean_attr_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), ht(ntree), attr(ntree), weight(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: mean_attr_
real(c_double) :: dbh_, attr_, ht_, weight_, weight_sum, attr_sum
integer(c_int) :: i, species_

!Initialize variables
mean_attr_ = 0.0_c_double
weight_sum = 0.0_c_double
attr_sum = 0.0_c_double

!Determine trees to include in mean calculation
do i = 1, ntree, 1

    attr_ = attr(i)
    weight_ = weight(i)
    dbh_ = dbh(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(attr_) .or. ieee_is_nan(weight_) .or. ieee_is_nan(dbh_) &
    .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then
        attr_sum = attr_sum + (attr_ * weight_)
        weight_sum = weight_sum + weight_
    end if

end do

!Calculate average
if(weight_sum > 0.0_c_double) mean_attr_ = attr_sum / weight_sum

end subroutine mean_attr

!###############################################################################
!This function counts the number of tree records between specified DBH and HT
!ranges and for select species.
!###############################################################################

subroutine count_rec(dbh, ht, species, dmin, dmax, hmin, &
hmax, ntree, count_) bind(c, name = "count_rec_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), ht(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: count_
real(c_double) :: dbh_, ht_
integer(c_int) :: i, species_

!Initialize variables
count_ = 0.0_c_double

!Determine trees to include in count
do i = 1, ntree, 1

    dbh_ = dbh(i)
    ht_ = ht(i)
    species_ = species(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(dbh_) .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then
        count_ = count_ + 1.0_c_double
    end if

end do

end subroutine count_rec

!###############################################################################
!This function determines the minimum value for an input attribute. This can 
!be calculated for custom size ranges and for select species.
!###############################################################################

subroutine min_attr(attr, dbh, ht, species, dmin, dmax, hmin, &
hmax, ntree, min_attr_) bind(c, name = "min_attr_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), ht(ntree), attr(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: min_attr_
real(c_double) :: dbh_, attr_, ht_
integer(c_int) :: i, species_
logical :: first_match

!Initialize variables
min_attr_ = 0.0_c_double
first_match = .true.

!Look for min
do i = 1, ntree, 1

    dbh_ = dbh(i)
    species_ = species(i)
    ht_ = ht(i)
    attr_ = attr(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(attr_) .or. ieee_is_nan(dbh_) .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then

        ! Handle the first valid tree encountered vs subsequent comparisons
        if (first_match) then
            min_attr_ = attr_
            first_match = .false.
        else
            if (attr_ < min_attr_) min_attr_ = attr_
        endif
    end if

end do

end subroutine min_attr

!###############################################################################
!This function determines the maximum value for an input attribute. This can 
!be calculated for custom size ranges and for select species.
!###############################################################################

subroutine max_attr(attr, dbh, ht, species, dmin, dmax, hmin, &
hmax, ntree, max_attr_) bind(c, name = "max_attr_c")
use constants
implicit none

!Arguments
integer(c_int), intent(in) :: ntree, species(ntree)
real(c_double), intent(in) :: dbh(ntree), ht(ntree), attr(ntree)
real(c_double), intent(in) :: dmin, dmax, hmin, hmax
real(c_double), intent(out) :: max_attr_
real(c_double) :: dbh_, attr_, ht_
integer(c_int) :: i, species_
logical :: first_match

!Initialize variables
max_attr_ = 0.0_c_double
first_match = .true.

!Look for max
do i = 1, ntree, 1

    dbh_ = dbh(i)
    species_ = species(i)
    ht_ = ht(i)
    attr_ = attr(i)

    !Determine if tree should be skipped in calculation
    if (ieee_is_nan(attr_) .or. ieee_is_nan(dbh_) .or. ieee_is_nan(ht_)) cycle

    if(dbh_ >= dmin .and. dbh_ < dmax .and. &
       ht_ >= hmin .and. ht_ < hmax .and. &
       species_ == 1) then
        ! Handle the first valid tree encountered vs subsequent comparisons
        if (first_match) then
            max_attr_ = attr_
            first_match = .false.
        else
            if (attr_ > max_attr_) max_attr_ = attr_
        end if
    endif

end do

end subroutine max_attr



