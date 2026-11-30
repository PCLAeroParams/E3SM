#ifdef HAVE_CONFIG_H
#include "config.h"
#endif

module partmcsl_advection_mod
!   Terms like "elem" and "element" refer to Homme's spectral elements and related data structures.
!   Terms such as "cell" and "fv" refer to the physics grid's finite volume cells.

  use bndry_mod, only          : ghost_exchangeVfull
  use coordinate_systems_mod, only : cartesian3D_t, spherical_polar_t, &
                                     distance, change_coordinates
  use control_mod, only: cubed_sphere_map, dt_tracer_factor, dt_remap_factor, vert_remap_q_alg
  use cube_mod, only: ref2sphere
  use dimensions_mod, only     : nlev, nlevp, np, nelemd
  use edge_mod, only           : initGhostBuffer3D, FreeGhostBuffer3D
  use edgetype_mod, only       : GhostBuffer3D_t
  use element_mod, only        : element_t
  use gllfvremap_mod, only     : gfr_g2f_scalar, gfr_f_get_cartesian3d
  use hybvcoord_mod, only      : hvcoord_t
  use kinds, only              : real_kind, iulog
  use parallel_mod, only       : parallel_t, abortmp
  use perf_mod, only           : t_startf, t_stopf
  use physical_constants, only : rearth
  use time_mod, only           : TimeLevel_t
  use vertremap_base, only     : remap1
  use partmcsl_mod

  implicit none
  private

  public :: partmcsl_init, partmcsl_finalize, partmcsl_test
  public :: partmcsl_step_forward, partmcsl_vertical_step, partmcsl_vertical_partition
  public :: partmcsl_exchange_source_partition
  public :: partmcsl_permute_pg_q_cells
  public :: source_partition_t, src_partition
  public :: partmcsl_get_subcell_static_area
#ifdef PARTMCSL_DIAG_TILING
  public :: partmcsl_report_tiling
#endif

  !=====================================
  ! PartMCSL local finite volume mesh
  !
  ! One local mesh for each element owned by this rank.  For each elem(ie),
  ! ie = 1,...,nelemd:
  !
  !  fv_mesh%points(1:4, ci, in, ie) gives the coordinates of the 4 vertices of fv subcell
  !     `ci` (in [1:4]) of element `in` (in [1, nneighbors]) in elem(ie)'s neighbor list.
  !  fv_mesh%elem_global_id(ci, in, ie) gives Homme's global index of element `in` in
  !     elem(ie)'s neighbor list.
  !  fv_mesh%nneighbors(ie) gives the number of neighboring elements that elem(ie) has.
  !  fv_mesh%my_elem_local_idx(ie) gives the local index, in [1,nneighbors(ie)], of elem(ie);
  !     i.e., it's the index of "self" in the list of neighbors.
  type :: local_fv_mesh_t
    type(cartesian3D_t), allocatable :: points(:,:,:,:) ! (nverts, nphys_cell_per_elem, max_num_neighbors, nelemd)
    real(real_kind), allocatable :: subcell_area(:,:,:) ! (nphys_cell_per_elem, max_num_neighbors, nelemd)
    integer, allocatable :: elem_global_id(:,:,:) !(nphys_cell_per_elem, max_num_neighbors, nelemd)
    integer, allocatable :: nneighbors(:) ! (nelemd)
    integer, allocatable :: my_elem_local_idx(:) ! (nelemd)
    integer :: max_nneighbors
  end type
  
  !=====================================
  ! PartMCSL local source partition
  !
  ! dest_cell_idxs(j, k, ci, ie) for j in [1, ndest(k,ci,ie)] lists the local cell indices 
  !     (in a local_fv_mesh_t) of fv cells that subcell ci of elem(ie) sends to at level k.
  !     Its values are in [1,nphys_cell_per_elem*fv_mesh%nneighbors(ie)].
  !     Entries for j > ndest(k,ci,ie) are set to -1.
  ! dest_portions(j, k, ci, ie) for j in [1, ndest(k,ci,ie)] is the fraction, in [0,1], of
  !     subcell ci of elem(ie) that needs to be sent to fv_mesh cell dest_cell_idxs(j, k, ci, ie)
  !     at vertical level k.  This is source-normalized (ov_area / src_area), so
  !     Sum_j dest_portions(j, k, ci, ie) = 1 by construction of calc_src_partition
  !     (see partmcsl.cpp:158 assertion).
  ! src_area(k, ci, ie) is the sphere-triangle area of the advected subcell (i.e.
  !     the forward image of subcell ci of elem(ie) at level k).  Same numerator
  !     dividend used by calc_src_partition on the C++ side (partmcsl.cpp:105-110).
  !     NOTE: currently unused by the runtime mass-update path.
  !     Kept allocated and populated for diagnostics / future divergent-flow
  !     bookkeeping.
  ! ndest(k,ci,ie) is the number of fv cells that subcell ci of elem(ie) sends to at
  !     vertical level k.
  type :: source_partition_t
    integer, allocatable :: ndest(:,:,:) ! (nlev, nphys_cell_per_elem, nelemd)
    integer, allocatable :: dest_cell_idxs(:,:,:,:) ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
    real(real_kind), allocatable :: dest_portions(:,:,:,:) ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
    real(real_kind), allocatable :: src_area(:,:,:) ! (nlev, nphys_cell_per_elem, nelemd)
  end type

  !=====================================
  ! PartMCSL arrival partition (full-stencil contributions received at each owned destination)
  !
  ! For each element `je` owned by this rank, for each destination subcell `cj` of `je`
  ! and each vertical level k:
  !   nsrc(k, cj, je) is the number of source records contributing to (je, cj, k).
  !   src_gid(d, k, cj, je) is the GlobalID of the source element (any rank).
  !   src_subcell(d, k, cj, je) is the source subcell within that element [1:4].
  !   src_frac(d, k, cj, je) is the fraction of the source cell delivered into (je, cj).
  !   src_static_area(d, k, cj, je) is the source subcell's static Eulerian area
  !     Note src_static_area could be looked up locally at the destination via
  !     fv_mesh (a_src is static and available for any neighbor), but it is
  !     packed into the exchange payload alongside src_frac to keep the arrival
  !     pattern uniform -- one record => one contribution, no per-record neighbor-index search.
  !   src_lneighbor(d, k, cj, je) is the local index of the source in je's neighbor list:
  !     0 sentinel means "self" (source == je) -- reads q from local state;
  !     1..nneighbors(je) means use je's halo at slot src_lneighbor (foreign or local-non-self).
  !
  ! Full stencil: holds every record targeting je from every source -- foreign,
  ! local-non-self, and self.  Foreign + local-non-self arrive via ghost exchange;
  ! self records are injected directly from src_partition at unpack time.
  type :: arrival_partition_t
    integer, allocatable :: nsrc(:,:,:)             ! (nlev, nphys_cell_per_elem, nelemd)
    integer, allocatable :: src_gid(:,:,:,:)        ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
    integer, allocatable :: src_subcell(:,:,:,:)    ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
    real(real_kind), allocatable :: src_frac(:,:,:,:) ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
    real(real_kind), allocatable :: src_static_area(:,:,:,:) ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
    real(real_kind), allocatable :: src_area_advected(:,:,:,:) ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
    integer, allocatable :: src_lneighbor(:,:,:,:)  ! (max_ndest, nlev, nphys_cell_per_elem, nelemd)
  end type

  ! Gate for partmcsl_test's internal checks.  Always on for now; flip to .false.
  ! to skip the (cheap but non-trivial) self-tests at startup.
  logical :: do_checks = .true.

  ! Constants
  real(real_kind), parameter :: zero = 0.0_real_kind, &
                                 one = 1.0_real_kind, &
                                half = 0.5_real_kind
  real(kind=real_kind), parameter :: fp_tol = 1e-14_real_kind

  !=====================================
  ! Ghost-exchange buffer sizing for source-partition exchange.
  !
  ! Per element, per vertical level, the packed payload is:
  !   nphys_cell_per_elem ndest values (one per source subcell), cast int->real
  !   nphys_cell_per_elem a_src values (static Eulerian source area; used by
  !     arrival-tiling mass update in partmcsl_step_forward Phase C)
  !   nphys_cell_per_elem src_area_advected values (Lagrangian advected area
  !     of the source parcel; kept for reconstructing ov_area = frac *
  !     src_area_advected at the destination, needed by the tiling
  !     diagnostic partmcsl_report_tiling)
  !   nphys_cell_per_elem * max_ndest * 3 record words: (gid_dest, subcell_dest, frac)
  !
  ! Records beyond ndest(k,ci,ie) are zero-padded; ndest is the trusted count at unpack.
  ! Choose ghost-buffer dims (np, nhc) so np*(nhc+1) >= pmcsl_payload_words.
  integer, parameter :: pmcsl_payload_words = 3 * nphys_cell_per_elem &
                          + nphys_cell_per_elem * max_ndest * 3
  ! For default constants (4, 36) -> 12 + 432 = 444.  (22, 21) gives 22*22 = 484.
  integer, parameter :: pmcsl_ghost_np  = 22
  integer, parameter :: pmcsl_ghost_nhc = 21
  integer, parameter :: pmcsl_ghost_slot = pmcsl_ghost_np * (pmcsl_ghost_nhc + 1)

  !=====================================
  ! Ghost-exchange buffer sizing for the q halo.
  !
  ! Per element, per vertical level, the packed payload is:
  !   nphys_cell_per_elem * pmcsl_nq reals -- pg_q(ci, k, t, ie) for ci=1..4, t=1..pmcsl_nq.
  ! pmcsl_nq is the number of partmcsl-advected tracers.
  ! For dcmip 2012 test 1.1 these are slots 5..7 of pg_data%q (Q5..Q7),
  ! mirroring the DCMIP Q1..Q3 tracers.  Q4 (SL, 1 - 0.3*(q1+q2+q3)) has no
  ! partmcsl companion.  qsize=7 chosen to avoid the compose SL blocksize=8
  ! auto-vectorization branch, which corrupts the SL reference at qsize=8.
  ! TODO: isolate the hard-coded DCMIP2012 test case stuff inside an #ifdef
  ! TODO: write the general case for PartMC
  integer, parameter :: pmcsl_nq = 3
  integer, parameter :: pmcsl_q_payload_words = nphys_cell_per_elem * pmcsl_nq
  ! input args for halo exchange, repurposed for dcmip2012 test here.
  ! For (4, 3): np*(nhc+1) = 4*4 = 16, exact fit for payload = 16.
  integer, parameter :: pmcsl_q_ghost_np  = 4
  integer, parameter :: pmcsl_q_ghost_nhc = 3
  integer, parameter :: pmcsl_q_ghost_slot = pmcsl_q_ghost_np * (pmcsl_q_ghost_nhc + 1)

  type(local_fv_mesh_t), private :: fv_mesh
  type(source_partition_t) :: src_partition
  type(arrival_partition_t) :: arrival_partition
  type(GhostBuffer3D_t), private :: partmcsl_ghostbuf
  logical, private :: ghostbuf_initialized = .false.
  type(GhostBuffer3D_t), private :: partmcsl_q_ghostbuf
  logical, private :: q_ghostbuf_initialized = .false.
  ! Permutation from gllfvremap's flat FV cell index k to partmcsl's subcell
  ! index ci.  Both modules tile the reference element (a, b) in [-1,1]^2 but
  ! with different orderings:
  !   gllfvremap: k = nphys*(j-1) + i, with i <-> a (1st ref coord, fast index)
  !               and j <-> b (2nd ref coord, slow index).
  !   partmcsl:   ci = 1..4 walks the four (a,b) quadrants CCW from (low-a,
  !               low-b); see ref_coords_ab.
  ! For pg2 the mapping ci -> k is:
  !   ci=1 (low-a, low-b)   <-> k=1
  !   ci=2 (high-a, low-b)  <-> k=2
  !   ci=3 (high-a, high-b) <-> k=4
  !   ci=4 (low-a, high-b)  <-> k=3
  ! Verified at init by check_gfr_partmcsl_subcell_map.
  !
  ! TODO: match partmcsl's internal ci convention with gllfvremap's so this
  ! permutation and the boundary translation in partmcsl_permute_pg_q_cells
  ! can be deleted.  Will need to adjust ref_coords_ab on the C++ side and any
  ! client of fv_mesh that assumes the partmcsl ci ordering.
  integer, parameter, private :: gfr_to_partmcsl_ci(nphys_cell_per_elem) = (/ 1, 2, 4, 3 /)
  ! q_halo(ci, t, k, l_local, je) holds neighbor-q values after exchange:
  !   ci: source subcell [1..nphys_cell_per_elem]
  !   t : partmcsl tracer slot [1..pmcsl_nq]
  !   k : vertical level [1..nlev]
  !   l_local: local neighbor index of source in je's neighbor list [1..nneighbors(je)]
  !   je: this rank's owned element index [1..nelemd]
  ! Self contributions are NOT in the halo; consumer reads them from local pg_q.
  ! TODO: q_halo is a stand-in (for the DCMIP tests only) for aerosol_state
  real(real_kind), allocatable, private :: q_halo(:,:,:,:,:)
  
  contains

subroutine partmcsl_init(par, elem)
    type(parallel_t), intent(in) :: par
    type(element_t), intent(in) :: elem(:)
    !
    ! local variables
    !
    integer :: ie, in, ci, vi
    type(cartesian3D_t) :: p_cart
    real(real_kind) :: a, b
    integer :: num_neighbors, max_num_neighbors
    !
    ! not used, but needed for interfaces
    !
    integer :: facenum
    type(spherical_polar_t) :: p_sph

    call t_startf('partmcsl_init')
    !--------------------------------------------
    ! make sure we're ok to get started
    !--------------------------------------------
    if (cubed_sphere_map /= 2) then
      call abortmp("partmcsl only supports cubed_sphere_map = 2.")
    endif
    if (dt_tracer_factor /= dt_remap_factor) then
      call abortmp("partmcsl requires dt_tracer_factor == dt_remap_factor.")
    endif
    
    if (par%masterproc) then
      write(iulog,*) 'partmcsl: entering partmcsl_init, nelemd ', nelemd
    endif
    
    !--------------------------------------------
    ! allocate memory for fv meshes
    !--------------------------------------------
    allocate(fv_mesh%nneighbors(nelemd))
    allocate(fv_mesh%my_elem_local_idx(nelemd))
    fv_mesh%my_elem_local_idx = -1
    max_num_neighbors = 0
    do ie = 1, nelemd
      num_neighbors = elem(ie)%desc%actual_neigh_edges + 1
      fv_mesh%nneighbors(ie) = num_neighbors
      if (num_neighbors > max_num_neighbors) max_num_neighbors = num_neighbors
    enddo
    
    if (minval(fv_mesh%nneighbors) < 9) then
      if (minval(fv_mesh%nneighbors) /= 8) then
        call abortmp("partmcsl expects 8 or 9 neighbors for each element.")
      endif
    else 
      if (max_num_neighbors /= 9) then
        call abortmp("partmcsl assumes regular cubed sphere meshes (no RRM).")
      endif
    endif

    fv_mesh%max_nneighbors = max_num_neighbors
    allocate(fv_mesh%points(nverts, nphys_cell_per_elem, max_num_neighbors, nelemd))
    allocate(fv_mesh%elem_global_id(nphys_cell_per_elem, max_num_neighbors, nelemd))
    allocate(fv_mesh%subcell_area(nphys_cell_per_elem, max_num_neighbors, nelemd))
    fv_mesh%elem_global_id = -1
    fv_mesh%subcell_area = zero
    
    !--------------------------------------------
    ! allocate memory for source partitions
    !--------------------------------------------
    allocate(src_partition%dest_cell_idxs(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    allocate(src_partition%dest_portions(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    allocate(src_partition%src_area(nlev, nphys_cell_per_elem, nelemd))
    allocate(src_partition%ndest(nlev, nphys_cell_per_elem, nelemd))
    src_partition%ndest = 0
    src_partition%dest_cell_idxs = -1
    src_partition%dest_portions = zero
    src_partition%src_area = zero

    !--------------------------------------------
    ! allocate memory for arrival partition (foreign contributions in)
    !--------------------------------------------
    allocate(arrival_partition%nsrc(nlev, nphys_cell_per_elem, nelemd))
    allocate(arrival_partition%src_gid(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    allocate(arrival_partition%src_subcell(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    allocate(arrival_partition%src_frac(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    allocate(arrival_partition%src_static_area(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    allocate(arrival_partition%src_area_advected(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    allocate(arrival_partition%src_lneighbor(max_ndest, nlev, nphys_cell_per_elem, nelemd))
    arrival_partition%nsrc = 0
    arrival_partition%src_gid = -1
    arrival_partition%src_subcell = -1
    arrival_partition%src_frac = zero
    arrival_partition%src_static_area = zero
    arrival_partition%src_area_advected = zero
    arrival_partition%src_lneighbor = -1

    !--------------------------------------------
    ! allocate q_halo: per owned je, per neighbor slot, holds neighbor q values
    ! after the q-halo exchange.  Self values are NOT stored here.
    !--------------------------------------------
    allocate(q_halo(nphys_cell_per_elem, pmcsl_nq, nlev, fv_mesh%max_nneighbors, nelemd))
    q_halo = zero

    !--------------------------------------------
    ! allocate the ghost-exchange buffer used for source-partition communication
    !--------------------------------------------
    if (pmcsl_ghost_slot < pmcsl_payload_words) then
      call abortmp('partmcsl: pmcsl_ghost_slot too small for payload; recompute (np, nhc).')
    endif
    call initGhostBuffer3D(partmcsl_ghostbuf, nlev, pmcsl_ghost_np, pmcsl_ghost_nhc)
    ghostbuf_initialized = .true.

    !--------------------------------------------
    ! allocate the ghost-exchange buffer used for q-halo communication
    !--------------------------------------------
    if (pmcsl_q_ghost_slot < pmcsl_q_payload_words) then
      call abortmp('partmcsl: pmcsl_q_ghost_slot too small for payload; recompute (np, nhc).')
    endif
    call initGhostBuffer3D(partmcsl_q_ghostbuf, nlev, pmcsl_q_ghost_np, pmcsl_q_ghost_nhc)
    q_ghostbuf_initialized = .true.
    
    !--------------------------------------------
    ! construct local mesh for each local element
    !--------------------------------------------
    do ie = 1, nelemd ! loop over elements owned by this rank
      !
      ! create a local mesh of physics cells 
      !
      do in = 1, fv_mesh%nneighbors(ie) ! loop over element neighbors
        ! neighbor corners defined by bndry_mod.F90 and stored in 
        !           elem(ie)%desc%neigh_corners(:,in)
        ! 
        ! find this element is in its own neighbors list
        if (elem(ie)%GlobalId == elem(ie)%desc%globalID_neigh_corners(in)) then
          fv_mesh%my_elem_local_idx(ie) = in
        endif
                
        do ci = 1, nphys_cell_per_elem ! loop over subcells in element
          do vi = 1, nverts ! loop over vertices in subcell
            ! subcells are defined in the reference quadrilateral's (a,b) coordinates;
            ! see subroutine ref_coords_ab.
            call ref_coords_ab(a, b, ci-1, vi-1) ! ref_coords_ab uses 0-based indexing
            ! spherical coordinates of subcells are then defined through the reference quad
            ! to sphere map.
            ! see cube_mod.F90.  On output, p_cart has the sphere point's xyz coords.
            p_sph = ref2sphere(a, b, elem(ie)%desc%neigh_corners(:,in), cubed_sphere_map, elem(ie)%corners, facenum, p_cart)
            fv_mesh%points(vi, ci, in, ie) = p_cart
          enddo ! loop over vertices in subcell
          fv_mesh%elem_global_id(ci, in, ie) = elem(ie)%desc%globalID_neigh_corners(in)
          fv_mesh%subcell_area(ci, in, ie) = &
              tri_area(fv_mesh%points(1, ci, in, ie), &
                       fv_mesh%points(2, ci, in, ie), &
                       fv_mesh%points(3, ci, in, ie)) + &
              tri_area(fv_mesh%points(1, ci, in, ie), &
                       fv_mesh%points(3, ci, in, ie), &
                       fv_mesh%points(4, ci, in, ie))
        enddo ! loop over subcells in element
      enddo ! loop over element neighbors
    enddo ! loop over elements owned by this rank
       
    !
    ! check to make sure we found each element in the sets of neighbors
    !
    do ie = 1, nelemd
      if (fv_mesh%my_elem_local_idx(ie) == -1) then
        call abortmp('elem "self" not found in neighbors')
      endif
    enddo
    
    call partmcsl_init_local(nelemd)
    call init_local_meshes(nelemd, fv_mesh%nneighbors, fv_mesh%my_elem_local_idx, &
      fv_mesh%points, fv_mesh%subcell_area)
    
    if (par%masterproc) then
#ifdef PARTMCSL_VERT_FRAC_REMAP
      write(iulog,*) 'partmcsl: vertical remap = fraction partition (PARTMCSL_VERT_FRAC_REMAP)'
#else
      write(iulog,*) 'partmcsl: vertical remap = remap1, vert_remap_q_alg ', vert_remap_q_alg
#endif
      write(iulog,*) 'partmcsl: exiting partmcsl_init'
    endif
    call t_stopf('partmcsl_init')
end subroutine partmcsl_init
  
subroutine ij_idx_from_corner_idx(iloc, jloc, corner_idx)
    integer, intent(out) :: iloc, jloc
    integer, intent(in) :: corner_idx
    select case (corner_idx)
        case (1)
            iloc = 1; jloc = 1
        case (2)
            iloc = 4; jloc = 1
        case (3)
            iloc = 4; jloc = 4
        case (4)
            iloc = 1; jloc = 4
        case default
            call abortmp("corner_idx out of range")
    end select
end subroutine

subroutine partmcsl_test(par, elem)
  type(parallel_t), intent(in) :: par
  type(element_t), intent(in) :: elem(:)

  if (do_checks) then
      call check_ij_corners(par, elem)
      call check_gfr_partmcsl_subcell_map(par, elem)
      call partmcsl_check_elem_area(par, elem)
      call test_identity_exchange(par, elem)
      call test_topology_coverage(par, elem)
      call test_sum_to_one(par, elem)
  endif
  if (par%masterproc) then
      write(iulog,*) "partmcsl_test: all tests passed."
  endif
end subroutine


! Reset src_partition to all-zero / no destinations (every test starts from a
! known-empty state so leftover entries don't contaminate the next test).
subroutine reset_src_partition()
  src_partition%ndest          = 0
  src_partition%dest_cell_idxs = -1
  src_partition%dest_portions  = zero
  src_partition%src_area       = zero
end subroutine reset_src_partition

! Unit testing: Populate src_partition with the identity mapping: each (ie, ci, k) sends 100%
! to its own (ie, ci, k).  dest_cell_idxs uses the flat 0-based index produced
! by the C++ side: (in_self - 1) * nphys_cell_per_elem + (ci - 1).
subroutine fill_identity_src_partition()
  integer :: ie, ci, k, in_self
  call reset_src_partition()
  do ie = 1, nelemd
    in_self = fv_mesh%my_elem_local_idx(ie)
    do k = 1, nlev
      do ci = 1, nphys_cell_per_elem
        src_partition%ndest(k, ci, ie) = 1
        src_partition%dest_cell_idxs(1, k, ci, ie) = &
            (in_self - 1) * nphys_cell_per_elem + (ci - 1)
        src_partition%dest_portions(1, k, ci, ie) = one
        ! Synthetic: the "advected" source area equals the static area since the
        ! identity map is the no-motion case.  Under the (frac * src_area / A_dst)
        ! step 3 update this gives q_new = 1 * (A_static / A_static) * q_src = q_src
        ! for self -> self, i.e., the identity test still preserves q exactly.
        src_partition%src_area(k, ci, ie) = &
            fv_mesh%subcell_area(ci, in_self, ie)
      enddo
    enddo
  enddo
end subroutine fill_identity_src_partition

! Unit testing: Populate src_partition so that each (ie, ci, k) distributes evenly across all
! nneighbors(ie) of its neighbors (including self), targeting the same subcell
! ci in each neighbor.  Each fraction equals 1/nneighbors(ie); per-source totals
! sum exactly to 1.0.
subroutine fill_uniform_src_partition()
  integer :: ie, ci, k, in, in_self
  real(real_kind) :: frac
  call reset_src_partition()
  do ie = 1, nelemd
    in_self = fv_mesh%my_elem_local_idx(ie)
    frac = one / real(fv_mesh%nneighbors(ie), real_kind)
    do k = 1, nlev
      do ci = 1, nphys_cell_per_elem
        src_partition%ndest(k, ci, ie) = fv_mesh%nneighbors(ie)
        do in = 1, fv_mesh%nneighbors(ie)
          src_partition%dest_cell_idxs(in, k, ci, ie) = &
              (in - 1) * nphys_cell_per_elem + (ci - 1)
          src_partition%dest_portions(in, k, ci, ie) = frac
        enddo
        ! Synthetic: source area = static area of the source subcell.  Under the
        ! new step 3 update this synthetic partition no longer preserves a constant
        ! tracer exactly (destination-side sum is not identically 1 when
        ! neighbouring subcell areas differ), but it still validates the exchange
        ! plumbing that test_sum_to_one / test_topology_coverage were written for.
        src_partition%src_area(k, ci, ie) = &
            fv_mesh%subcell_area(ci, in_self, ie)
      enddo
    enddo
  enddo
end subroutine fill_uniform_src_partition

! Test 1: identity exchange.
!   With every source cell mapping 100% to itself, foreign and local-non-self
!   neighbor slots contribute nothing (their gid_dest never matches je).  Only
!   self-arrivals appear: exactly one record per (je, cj, k) with src_gid ==
!   je%GlobalID, src_subcell == cj, src_frac == 1.
subroutine test_identity_exchange(par, elem)
  type(parallel_t), intent(in) :: par
  type(element_t),  intent(in) :: elem(:)
  integer :: ie, ci, k
  real(real_kind), parameter :: id_tol = 1e-12_real_kind

  call fill_identity_src_partition()
  call partmcsl_exchange_source_partition(par, 0, elem, 1, nelemd)

  do ie = 1, nelemd
    do k = 1, nlev
      do ci = 1, nphys_cell_per_elem
        if (arrival_partition%nsrc(k, ci, ie) /= 1) then
          write(iulog,*) 'test_identity_exchange: arrival count mismatch at ie=', ie, &
              ' cj=', ci, ' k=', k, ' got=', arrival_partition%nsrc(k, ci, ie), &
              ' expected= 1'
          call abortmp('test_identity_exchange failed: arrival count.')
        endif
        if (arrival_partition%src_gid(1, k, ci, ie) /= elem(ie)%GlobalID) then
          call abortmp('test_identity_exchange failed: src_gid not self.')
        endif
        if (arrival_partition%src_subcell(1, k, ci, ie) /= ci) then
          call abortmp('test_identity_exchange failed: src_subcell /= cj.')
        endif
        if (abs(arrival_partition%src_frac(1, k, ci, ie) - one) > id_tol) then
          call abortmp('test_identity_exchange failed: src_frac /= 1.')
        endif
      enddo
    enddo
  enddo

  if (par%masterproc) then
    write(iulog,*) 'partmcsl_test: identity exchange passed.'
  endif
end subroutine test_identity_exchange

! Look up nneighbors of an element by global id, scanning locally-owned elements.
! Returns -1 if the gid is not on this rank.
function lookup_owned_nneighbors(elem, gid) result (n)
  type(element_t), intent(in) :: elem(:)
  integer,         intent(in) :: gid
  integer :: n, ie_local
  n = -1
  do ie_local = 1, nelemd
    if (elem(ie_local)%GlobalID == gid) then
      n = fv_mesh%nneighbors(ie_local)
      return
    endif
  enddo
end function lookup_owned_nneighbors

! Test 2: topology coverage.
!   Use the uniform synthetic src_partition (each ie sends 1/nneighbors(ie) to
!   each of its neighbors at the same subcell, including self).  After exchange,
!   under the full-stencil contract, every owned je must receive exactly one
!   record per neighbor of je (foreign, local non-self, and self) at every
!   (cj, k).  Each record's source-subcell equals cj (the receiver subcell),
!   src_gid is one of je's neighbor GlobalIDs, and src_frac is 1/nneighbors(src_gid)
!   which on a cubed-sphere mesh is either 1/8 (corner element) or 1/9 (interior).
subroutine test_topology_coverage(par, elem)
  type(parallel_t), intent(in) :: par
  type(element_t),  intent(in) :: elem(:)
  integer :: je, in, ci, k, d, expected_count
  integer :: nbr_gid
  logical :: found_in_neighbors
  real(real_kind) :: expected_frac

  call fill_uniform_src_partition()
  call partmcsl_exchange_source_partition(par, 0, elem, 1, nelemd)

  do je = 1, nelemd
    expected_count = fv_mesh%nneighbors(je)

    do k = 1, nlev
      do ci = 1, nphys_cell_per_elem
        if (arrival_partition%nsrc(k, ci, je) /= expected_count) then
          write(iulog,*) 'test_topology_coverage: arrival count mismatch at je=', je, &
              ' cj=', ci, ' k=', k, ' got=', arrival_partition%nsrc(k, ci, je), &
              ' expected=', expected_count
          call abortmp('test_topology_coverage failed: arrival count.')
        endif
        do d = 1, arrival_partition%nsrc(k, ci, je)
          ! source subcell must equal the receiver subcell ci
          if (arrival_partition%src_subcell(d, k, ci, je) /= ci) then
            call abortmp('test_topology_coverage failed: unexpected src_subcell.')
          endif
          ! source gid must appear in je's neighbor list (self is allowed)
          nbr_gid = arrival_partition%src_gid(d, k, ci, je)
          found_in_neighbors = .false.
          do in = 1, fv_mesh%nneighbors(je)
            if (fv_mesh%elem_global_id(1, in, je) == nbr_gid) then
              found_in_neighbors = .true.
              exit
            endif
          enddo
          if (.not. found_in_neighbors) then
            call abortmp('test_topology_coverage failed: src_gid not a neighbor of je.')
          endif
          ! frac must be 1/nneighbors(source) -- either 1/8 (corner) or 1/9 (interior).
          expected_frac = one / 9.0_real_kind
          if (abs(arrival_partition%src_frac(d, k, ci, je) - expected_frac) > 1e-10_real_kind &
              .and. abs(arrival_partition%src_frac(d, k, ci, je) - one/8.0_real_kind) &
                    > 1e-10_real_kind) then
            write(iulog,*) 'test_topology_coverage: bad frac=', &
                arrival_partition%src_frac(d, k, ci, je)
            call abortmp('test_topology_coverage failed: src_frac not 1/8 or 1/9.')
          endif
        enddo
      enddo
    enddo
  enddo

  if (par%masterproc) then
    write(iulog,*) 'partmcsl_test: topology coverage passed.'
  endif
end subroutine test_topology_coverage

! Test 3: conservation / sum-to-one with cross traffic.
!   Use the uniform synthetic src_partition.  At every owned (je, cj, k) the
!   total contribution (local-self + local-other + remote) should equal
!   sum over n in je's neighbors of 1/nneighbors(n).  We can compute this exact
!   expected value when every neighbor of je is locally owned (so we know its
!   nneighbors directly); when je has any foreign neighbor we still know the
!   count but not nneighbors of those foreign neighbors, so we accept either
!   1/8 or 1/9 contributions for foreign records and verify the resulting sum
!   is consistent with one of the admissible totals.  In all-9-neighbor
!   stencils the expected total is exactly 1.0.
subroutine test_sum_to_one(par, elem)
  type(parallel_t), intent(in) :: par
  type(element_t),  intent(in) :: elem(:)
  integer :: je, in, ci, k, d
  integer :: src_gid, owned_n
  real(real_kind) :: sum_total, expected
  real(real_kind), parameter :: sum_tol = 1e-12_real_kind

  call fill_uniform_src_partition()
  call partmcsl_exchange_source_partition(par, 0, elem, 1, nelemd)

  do je = 1, nelemd
    ! Build expected total inflow at (je, cj, k) under the uniform synthetic:
    ! each neighbor n of je (including self) contributes exactly one record per
    ! (cj, k) with frac = 1/nneighbors(n).  For owned n we read nneighbors
    ! directly; for foreign n we read frac from arrival_partition at (cj=1,k=1).
    expected = zero
    do in = 1, fv_mesh%nneighbors(je)
      src_gid = fv_mesh%elem_global_id(1, in, je)
      owned_n = lookup_owned_nneighbors(elem, src_gid)
      if (owned_n > 0) then
        expected = expected + one / real(owned_n, real_kind)
      else
        do d = 1, arrival_partition%nsrc(1, 1, je)
          if (arrival_partition%src_gid(d, 1, 1, je) == src_gid) then
            expected = expected + arrival_partition%src_frac(d, 1, 1, je)
            exit
          endif
        enddo
      endif
    enddo

    do k = 1, nlev
      do ci = 1, nphys_cell_per_elem
        ! Full stencil: total inflow at (je, cj, k) is the sum over every
        ! arrival_partition record (foreign + local non-self + self).
        sum_total = zero
        do d = 1, arrival_partition%nsrc(k, ci, je)
          sum_total = sum_total + arrival_partition%src_frac(d, k, ci, je)
        enddo

        if (abs(sum_total - expected) > sum_tol) then
          write(iulog,*) 'test_sum_to_one: mismatch at je=', je, ' cj=', ci, &
              ' k=', k, ' total=', sum_total, ' expected=', expected
          call abortmp('test_sum_to_one failed: total /= expected.')
        endif
      enddo
    enddo
  enddo

  ! Reset to a clean state so we don't leave synthetic data in place.
  call reset_src_partition()
  arrival_partition%nsrc              = 0
  arrival_partition%src_gid           = -1
  arrival_partition%src_subcell       = -1
  arrival_partition%src_frac          = zero
  arrival_partition%src_static_area   = zero
  arrival_partition%src_area_advected = zero

  if (par%masterproc) then
    write(iulog,*) 'partmcsl_test: sum-to-one passed.'
  endif
end subroutine test_sum_to_one
  
subroutine check_ij_corners(par, elem)
    type(parallel_t), intent(in) :: par
    type(element_t), intent(in) :: elem(:)
    !
    integer :: vi, iloc, jloc, ie, i, j
    type(cartesian3D_t) :: p_cart, elem_cart
    real(real_kind) :: a, b, dist
    integer :: facenum ! not used, but needed for interfaces
    type(spherical_polar_t) :: p_sph ! not used, but needed for interfaces
    logical :: error_out
    
    do ie = 1, nelemd
      do vi=1,4 ! loop over corners of current element, find gll i,j indices that match corner points
        iloc = -1
        jloc = -1
        
        ! get the element corner
        call ref_coords_ab(a, b, vi-1, vi-1)
        p_sph = ref2sphere(a, b, elem(ie)%corners3D, cubed_sphere_map, elem(ie)%corners, facenum, p_cart)
        
        ! find matching nodal indices
        do i=1,np
          do j=1,np
            elem_cart = change_coordinates(elem(ie)%spherep(i,j))
            dist = distance(p_cart, elem_cart)
            if (dist < fp_tol) then
              ! match found
              iloc = i
              jloc = j
            endif
          enddo
        enddo
        if (iloc == -1 .or. jloc == -1) then
          call abortmp("unable to match a corner with a gll node")
        endif
        error_out = .false.
        if (vi == 1) then
            if (iloc /= 1 .or. jloc /= 1) then
                write(iulog,*) 'partmcsl init: corner ', vi, ' has (i,j) index ', iloc, jloc
                error_out = .true.
            endif
        else if (vi == 2) then
            if (iloc /= 4 .or. jloc /= 1) then
                write(iulog,*) 'partmcsl init: corner ', vi, ' has (i,j) index ', iloc, jloc
                error_out = .true.
            endif
        else if (vi == 3) then
            if (iloc /= 4 .or. jloc /= 4) then
                write(iulog,*) 'partmcsl init: corner ', vi, ' has (i,j) index ', iloc, jloc
                error_out = .true.
            endif
        else
            if (iloc /= 1 .or. jloc /= 4) then
                write(iulog,*) 'partmcsl init: corner ', vi, ' has (i,j) index ', iloc, jloc
                error_out = .true.
            endif
        endif
      enddo
      if (error_out) then
        call abortmp('partmcsl_init error: unexpected indices in ij corners.')
      endif
    enddo
    if (par%masterproc) then
        write(iulog,*) "partmcsl_test: check_ij_corners passed."
    endif
end subroutine

! Verify that gfr_to_partmcsl_ci correctly maps partmcsl's ci ordering
! (ref_coords_ab, ci=1..4, CCW from low-(a,b)) to gllfvremap's flat FV-cell
! index k = nphys*(j-1) + i.  For each partmcsl subcell ci, take its (a,b)
! centroid via ref_coords_ab and map to xyz via ref2sphere; compare to the
! center xyz stored by gllfvremap at k = gfr_to_partmcsl_ci(ci).  A
! permutation bug shows up as a chord-length mismatch O(0.1)-O(1).
subroutine check_gfr_partmcsl_subcell_map(par, elem)
    type(parallel_t), intent(in) :: par
    type(element_t),  intent(in) :: elem(:)

    integer :: ie, ci, vi, k, i_fv, j_fv, facenum
    integer, parameter :: nphys_side = 2  ! pg2; gfr_to_partmcsl_ci is sized for this
    real(real_kind) :: a, b, a_p, b_p, dist
    ! Path A mirrors gllfvremap's center construction (average of four
    ! per-vertex ref2sphere outputs, no final sphere projection -- see the
    ! "[Projection bug 2023/11]" comment in gllfvremap_mod's center setup), so
    ! the only remaining disagreement is summation-order roundoff.
    real(real_kind), parameter :: map_tol = 1e-12_real_kind
    type(cartesian3D_t) :: p_partmcsl_xyz, p_gfr_xyz, p_vert_xyz
    type(spherical_polar_t) :: p_sph
    logical :: error_out

    error_out = .false.
    do ie = 1, nelemd
      do ci = 1, nphys_cell_per_elem
        ! Path A: partmcsl subcell center as the unprojected centroid of the
        ! four sphere-projected vertices.
        p_partmcsl_xyz%x = zero
        p_partmcsl_xyz%y = zero
        p_partmcsl_xyz%z = zero
        a_p = zero; b_p = zero
        do vi = 1, 4
          call ref_coords_ab(a, b, ci-1, vi-1)
          p_sph = ref2sphere(a, b, elem(ie)%corners3D, cubed_sphere_map, &
                             elem(ie)%corners, facenum, p_vert_xyz)
          p_partmcsl_xyz%x = p_partmcsl_xyz%x + p_vert_xyz%x
          p_partmcsl_xyz%y = p_partmcsl_xyz%y + p_vert_xyz%y
          p_partmcsl_xyz%z = p_partmcsl_xyz%z + p_vert_xyz%z
          a_p = a_p + a
          b_p = b_p + b
        end do
        p_partmcsl_xyz%x = 0.25_real_kind * p_partmcsl_xyz%x
        p_partmcsl_xyz%y = 0.25_real_kind * p_partmcsl_xyz%y
        p_partmcsl_xyz%z = 0.25_real_kind * p_partmcsl_xyz%z
        a_p = 0.25_real_kind * a_p
        b_p = 0.25_real_kind * b_p

        ! Path B: gllfvremap's stored FV cell center at the proposed k.
        k    = gfr_to_partmcsl_ci(ci)
        i_fv = mod(k - 1, nphys_side) + 1
        j_fv = (k - 1) / nphys_side + 1
        call gfr_f_get_cartesian3d(ie, i_fv, j_fv, p_gfr_xyz)

        dist = distance(p_partmcsl_xyz, p_gfr_xyz)
        if (dist > map_tol) then
          write(iulog,*) 'partmcsl init: subcell map mismatch ie=', ie, &
              ' ci=', ci, ' k=', k, ' (i_fv,j_fv)=', i_fv, j_fv, &
              ' (a_p,b_p)=', a_p, b_p, ' dist=', dist
          error_out = .true.
        endif
      end do
    end do

    if (error_out) then
      call abortmp('partmcsl_init error: gfr<->partmcsl subcell permutation mismatch.')
    endif
    if (par%masterproc) then
        write(iulog,*) "partmcsl_test: check_gfr_partmcsl_subcell_map passed."
    endif
end subroutine check_gfr_partmcsl_subcell_map

  subroutine partmcsl_check_elem_area(par, elem)
    type(parallel_t), intent(in) :: par
    type(element_t), intent(in) :: elem(:)
    real(real_kind) :: elem_area_sum, elem_area
    integer :: ie, ci    
    !
    ! check that subcell areas sum to element area
    !
    do ie=1, nelemd
        elem_area_sum = zero
        do ci = 1, nphys_cell_per_elem
          elem_area_sum = elem_area_sum + fv_mesh%subcell_area(ci, fv_mesh%my_elem_local_idx(ie), ie)
          if (fv_mesh%subcell_area(ci, fv_mesh%my_elem_local_idx(ie), ie) < fp_tol) then
            write(iulog,*) 'partmcsl init: zero area subcell found.'
            call abortmp('partmcsl init: zero area subcell found.')
          endif
        enddo
        elem_area = tri_area(elem(ie)%corners3D(1), &
                           elem(ie)%corners3D(2), &
                           elem(ie)%corners3D(3)) + &
                  tri_area(elem(ie)%corners3D(1), &
                           elem(ie)%corners3D(3), &
                           elem(ie)%corners3D(4))          
        if (abs(elem_area - elem_area_sum) > fp_tol) then
          write(iulog,*) 'partmcsl init: elem_area_sum = ', elem_area_sum, &
                        ' elem_area = ', elem_area, &
                        ' abs(diff) = ', abs(elem_area - elem_area_sum) 
          call abortmp("partmcsl element area mismatch.")
        endif
    enddo
  end subroutine
  
  subroutine partmcsl_finalize()
    if (allocated(fv_mesh%points)) then
      deallocate(fv_mesh%points)
      deallocate(fv_mesh%elem_global_id)
      deallocate(fv_mesh%nneighbors)
      deallocate(fv_mesh%my_elem_local_idx)
      deallocate(fv_mesh%subcell_area)
    endif
    if (allocated(src_partition%ndest)) then
      deallocate(src_partition%dest_cell_idxs)
      deallocate(src_partition%dest_portions)
      deallocate(src_partition%src_area)
      deallocate(src_partition%ndest)
    endif
    if (allocated(arrival_partition%nsrc)) then
      deallocate(arrival_partition%nsrc)
      deallocate(arrival_partition%src_gid)
      deallocate(arrival_partition%src_subcell)
      deallocate(arrival_partition%src_frac)
      deallocate(arrival_partition%src_static_area)
      deallocate(arrival_partition%src_area_advected)
      deallocate(arrival_partition%src_lneighbor)
    endif
    if (allocated(q_halo)) deallocate(q_halo)
    if (ghostbuf_initialized) then
      call FreeGhostBuffer3D(partmcsl_ghostbuf)
      ghostbuf_initialized = .false.
    endif
    if (q_ghostbuf_initialized) then
      call FreeGhostBuffer3D(partmcsl_q_ghostbuf)
      q_ghostbuf_initialized = .false.
    endif
  end subroutine partmcsl_finalize

  ! Translate pg_data%q's first dim between gllfvremap's flat FV cell order
  ! (used by gfr_dyn_to_fv_phys to seed the IC and by the NetCDF output
  ! writer) and partmcsl's CCW-from-low-(a,b) ci order (used by
  ! ref_coords_ab and fv_mesh).  See gfr_to_partmcsl_ci for the mapping
  ! table and the (a, b) convention shared by both modules.
  ! Call with to_partmcsl=.true. on entry to partmcsl's per-step routines,
  ! and to_partmcsl=.false. before returning control to the dycore.
  subroutine partmcsl_permute_pg_q_cells(q, to_partmcsl)
    real(real_kind), intent(inout) :: q(:, :, :, :)
    logical,         intent(in)    :: to_partmcsl
    real(real_kind) :: tmp(nphys_cell_per_elem)
    integer :: ci, k, t, ie

    if (size(q, 1) /= nphys_cell_per_elem) then
      call abortmp('partmcsl_permute_pg_q_cells: unexpected first-dim size.')
    endif

    do ie = 1, size(q, 4)
      do t = 1, size(q, 3)
        do k = 1, size(q, 2)
          if (to_partmcsl) then
            do ci = 1, nphys_cell_per_elem
              tmp(ci) = q(gfr_to_partmcsl_ci(ci), k, t, ie)
            enddo
          else
            do ci = 1, nphys_cell_per_elem
              tmp(gfr_to_partmcsl_ci(ci)) = q(ci, k, t, ie)
            enddo
          endif
          q(:, k, t, ie) = tmp
        enddo
      enddo
    enddo
  end subroutine partmcsl_permute_pg_q_cells

  !=====================================================================
  ! Static-area accessor for external diagnostics.
  !
  ! Returns fv_mesh%subcell_area(ci_partmcsl, in_self, ie), where ci_partmcsl
  ! is the PARTMCSL CI index corresponding to the caller's gfr flat (i, j)
  ! -- i.e., the source-cell static area used by partmcsl_step_forward's
  ! arrival-tiling mass update.
  !
  ! Callers that expect gfr flat cell ordering (e.g. dcmip2012_test1_1's
  ! mass diagnostic, which reads pg_data%q post-permute, in gfr order) pass
  ! (i_fv, j_fv) in gfr flat form: k_gfr = nphys*(j_fv-1) + i_fv.
  !
  ! Used to measure "mass in partmcsl's own metric" -- the diagnostic weight
  ! that the arrival-tiling scheme actually conserves.  Contrasts with
  ! gfr_f_get_area, which reports the same area rescaled per element to
  ! match sum(spheremp) (the GLL-side canonical measure); the two agree in
  ! aggregate per element but differ per subcell, which is exactly what
  ! creates diagnostic-vs-transport metric mismatch for concentrated tracers.
  function partmcsl_get_subcell_static_area(ie, i_fv, j_fv) result(area)
    integer, intent(in) :: ie, i_fv, j_fv
    real(real_kind) :: area
    integer :: k_gfr, ci
    integer, parameter :: nphys_side = 2   ! pg2
    k_gfr = nphys_side * (j_fv - 1) + i_fv
    ! Invert gfr_to_partmcsl_ci (a permutation) by linear scan.  For nphys=2
    ! the array is (/1,2,4,3/), 4 entries -- a hard-coded 4-cycle loop.
    do ci = 1, nphys_cell_per_elem
      if (gfr_to_partmcsl_ci(ci) == k_gfr) exit
    end do
    area = fv_mesh%subcell_area(ci, fv_mesh%my_elem_local_idx(ie), ie)
  end function partmcsl_get_subcell_static_area

#ifdef PARTMCSL_DIAG_TILING
  !=====================================================================
  ! Arrival-tiling diagnostic: for each destination (cj, k, je), compute
  !   sum_ov(dj) = Sum_si ov_area(si -> dj)
  !              = Sum_d src_frac(d) * src_area_advected(d)   over records
  ! and compare against the destination's static Eulerian area a_dst.
  !
  ! Physical arrival tiling asserts sum_ov(dj) == a_dst(dj): every point of
  ! the destination cell is covered by the union of advected source parcels
  ! that landed in it.  Deviations reveal either forward-Euler drift of the
  ! parcel geometry off the sphere (small, per-step) or halo stencil
  ! truncation (parcels overlap cells outside the local neighbor list; the
  ! missed contributions cause sum_ov < a_dst systematically).
  !
  ! Reports one line from masterproc per call:
  !   PARTMCSL_DIAG_TILING nstep=<n>  ratio (sum_ov/a_dst - 1)  min/max/mean:<...>
  !
  ! Cost: 2 MPI_Allreduce per call.  Call once per output snapshot or once
  ! per step depending on how much time-series is wanted.
  subroutine partmcsl_report_tiling(hybrid, nstep, nets, nete)
    use kinds,        only: iulog
    use hybrid_mod,   only: hybrid_t
    use parallel_mod

    type(hybrid_t), intent(in) :: hybrid
    integer,        intent(in) :: nstep, nets, nete

    real(real_kind) :: sum_ov, a_dst, ratio
    real(real_kind) :: local_min, local_max, local_sum_dev, local_sum_sqdev, local_count
    real(real_kind) :: global_min, global_max, global_sum_dev, global_sum_sqdev, global_count
    real(real_kind) :: mean_dev, rms_dev
    integer :: je, k, cj, d, ierr

    local_min       =  huge(one)
    local_max       = -huge(one)
    local_sum_dev   = zero
    local_sum_sqdev = zero
    local_count     = zero

    do je = nets, nete
      do k = 1, nlev
        do cj = 1, nphys_cell_per_elem
          sum_ov = zero
          do d = 1, arrival_partition%nsrc(k, cj, je)
            sum_ov = sum_ov + arrival_partition%src_frac(d, k, cj, je) &
                            * arrival_partition%src_area_advected(d, k, cj, je)
          enddo
          a_dst = fv_mesh%subcell_area(cj, fv_mesh%my_elem_local_idx(je), je)
          if (a_dst > zero) then
            ratio = sum_ov / a_dst - one   ! signed deviation from perfect tiling
            local_min       = min(local_min, ratio)
            local_max       = max(local_max, ratio)
            local_sum_dev   = local_sum_dev + ratio
            local_sum_sqdev = local_sum_sqdev + ratio * ratio
            local_count     = local_count + one
          endif
        enddo
      enddo
    enddo

    call MPI_Allreduce(local_min, global_min, 1, MPIreal_t, MPI_MIN, hybrid%par%comm, ierr)
    call MPI_Allreduce(local_max, global_max, 1, MPIreal_t, MPI_MAX, hybrid%par%comm, ierr)
    call MPI_Allreduce(local_sum_dev, global_sum_dev, 1, MPIreal_t, MPI_SUM, hybrid%par%comm, ierr)
    call MPI_Allreduce(local_sum_sqdev, global_sum_sqdev, 1, MPIreal_t, MPI_SUM, hybrid%par%comm, ierr)
    call MPI_Allreduce(local_count, global_count, 1, MPIreal_t, MPI_SUM, hybrid%par%comm, ierr)

    if (global_count > zero) then
      mean_dev = global_sum_dev / global_count
      rms_dev  = sqrt(max(zero, global_sum_sqdev / global_count))
    else
      mean_dev = zero
      rms_dev  = zero
    endif

    if (hybrid%masterthread .and. hybrid%par%masterproc) then
      write(iulog, '(a,i8,a,4es14.6)') &
        'PARTMCSL_DIAG_TILING nstep=', nstep, &
        '  (sum_ov/a_dst - 1) min/max/mean/rms:', &
        global_min, global_max, mean_dev, rms_dev
    endif
  end subroutine partmcsl_report_tiling
#endif

  ! Decode a flat C++ cell index (0-based) from src_partition%dest_cell_idxs into
  ! a 1-based (in_dest, ci_dest) pair.  See partmcsl.hpp:init_local_mesh_if_needed
  ! for the layout: cell_idx = nbr_idx * n_subcells_per_elem + subcell_idx (0-based).
  subroutine decode_local_dest_idx(local_dest_idx, in_dest, ci_dest)
    integer, intent(in)  :: local_dest_idx
    integer, intent(out) :: in_dest, ci_dest
    integer :: nbr0, sub0
    nbr0    = local_dest_idx / nphys_cell_per_elem
    sub0    = mod(local_dest_idx, nphys_cell_per_elem)
    in_dest = nbr0 + 1
    ci_dest = sub0 + 1
  end subroutine decode_local_dest_idx

  ! Pack the per-element, per-level payload for src_partition into a flat 1D buffer
  ! sized pmcsl_ghost_slot.  Layout (1-based indices):
  !   payload(1..nphys_cell_per_elem)              : ndest(k, ci=1..4, ie) cast to real
  !   payload(nphys_cell_per_elem+1..2*nphys_cell_per_elem)
  !                                                : src_area(k, ci=1..4, ie)  (sphere-triangle
  !                                                  area of advected subcell; needed at arrival
  !                                                  for the mass-conserving update)
  !   payload(2*nphys_cell_per_elem + (ci-1)*max_ndest*3 + (d-1)*3 + 1) : gid_dest
  !   payload(... + 2)                             : ci_dest (subcell in destination element)
  !   payload(... + 3)                             : dest_portions (fraction; source-normalized)
  ! Trailing entries (d > ndest) are zero.
  subroutine pack_payload(ie, k, payload)
    integer,              intent(in)  :: ie, k
    real(real_kind),      intent(out) :: payload(pmcsl_ghost_slot)
    integer :: ci, d, base, in_dest, ci_dest, gid_dest, ndest_here, in_self
    integer, parameter :: hdr = 3 * nphys_cell_per_elem   ! ndest + a_src + src_area_advected

    payload = zero
    in_self = fv_mesh%my_elem_local_idx(ie)

    do ci = 1, nphys_cell_per_elem
      payload(ci)                            = real(src_partition%ndest(k, ci, ie), real_kind)
      ! Pack the source cell's STATIC (Eulerian) area a_src, not its advected
      ! area, so the arrival side computes mass = q(si) * a_src * src_frac
      ! (Lagrangian-mass-conservative).  See arrival_partition_t doc-comment.
      payload(nphys_cell_per_elem + ci)      = fv_mesh%subcell_area(ci, in_self, ie)
      ! Pack the source cell's LAGRANGIAN advected area (tri_area of forward-
      ! Euler advected corners), for reconstructing ov_area = src_frac *
      ! src_area_advected at the destination in the tiling diagnostic.
      ! src_partition%src_area holds this from Phase A.
      payload(2 * nphys_cell_per_elem + ci)  = src_partition%src_area(k, ci, ie)
    enddo

    do ci = 1, nphys_cell_per_elem
      base = hdr + (ci - 1) * max_ndest * 3
      ndest_here = src_partition%ndest(k, ci, ie)
      do d = 1, ndest_here
        call decode_local_dest_idx(src_partition%dest_cell_idxs(d, k, ci, ie), &
                                   in_dest, ci_dest)
        gid_dest = fv_mesh%elem_global_id(1, in_dest, ie)
        if (real(gid_dest, real_kind) > 2.0_real_kind**52) then
          call abortmp('partmcsl pack_payload: gid exceeds safe int->real cast range.')
        endif
        payload(base + (d-1)*3 + 1) = real(gid_dest, real_kind)
        payload(base + (d-1)*3 + 2) = real(ci_dest,  real_kind)
        payload(base + (d-1)*3 + 3) = src_partition%dest_portions(d, k, ci, ie)
      enddo
    enddo
  end subroutine pack_payload

  ! Pack one ie's payload into every neighbor slot in the ghost buffer for every level.
  subroutine partmcsl_pack_source_partition(elem, nets, nete)
    type(element_t), intent(in) :: elem(:)
    integer,         intent(in) :: nets, nete
    real(real_kind) :: payload(pmcsl_ghost_slot)
    integer :: ie, k, l_local, l, is

    do ie = nets, nete
      do k = 1, nlev
        call pack_payload(ie, k, payload)
        do l_local = 1, elem(ie)%desc%actual_neigh_edges
          l  = elem(ie)%desc%loc2buf(l_local)
          is = elem(ie)%desc%putmapP_ghost(l)
          partmcsl_ghostbuf%buf(:, :, k, is) = &
              reshape(payload, (/ pmcsl_ghost_np, pmcsl_ghost_nhc + 1 /))
        enddo
      enddo
    enddo
  end subroutine partmcsl_pack_source_partition

  ! Unpack ghost buffer into arrival_partition.  Full stencil: for each owned je
  ! we collect every record that targets je from every source -- foreign, local
  ! non-self, and self.  Foreign + local non-self come through je's neighbor
  ! ghost slots; self records don't traverse ghost exchange (no self-edge) and
  ! are injected directly from src_partition at the end.
  subroutine partmcsl_unpack_arrival_partition(elem, nets, nete)
    type(element_t), intent(in) :: elem(:)
    integer,         intent(in) :: nets, nete
    real(real_kind) :: payload(pmcsl_ghost_slot)
    integer :: ie, k, l_local, l, is, ci, d, base
    integer :: src_elem_gid, src_ndest, gid_dest, ci_dest, cj, slot
    integer :: in_dest, in_dest_self, ci_dest_self
    integer, parameter :: hdr = 3 * nphys_cell_per_elem
    real(real_kind) :: frac, src_area_ci, src_area_advected_ci

    do ie = nets, nete
      arrival_partition%nsrc(:, :, ie) = 0
    enddo

    do ie = nets, nete
      do l_local = 1, elem(ie)%desc%actual_neigh_edges
        l  = elem(ie)%desc%loc2buf(l_local)
        is = elem(ie)%desc%getmapP_ghost(l)
        src_elem_gid = elem(ie)%desc%globalID(l)

        do k = 1, nlev
          payload = reshape(partmcsl_ghostbuf%buf(:, :, k, is), &
                            (/ pmcsl_ghost_slot /))
          do ci = 1, nphys_cell_per_elem
            src_ndest            = nint(payload(ci))
            src_area_ci          = payload(nphys_cell_per_elem + ci)
            src_area_advected_ci = payload(2 * nphys_cell_per_elem + ci)
            base = hdr + (ci - 1) * max_ndest * 3
            do d = 1, src_ndest
              gid_dest = nint(payload(base + (d-1)*3 + 1))
              ci_dest  = nint(payload(base + (d-1)*3 + 2))
              frac     =     payload(base + (d-1)*3 + 3)

              if (gid_dest == elem(ie)%GlobalID) then
                cj = ci_dest
                slot = arrival_partition%nsrc(k, cj, ie) + 1
                if (slot > max_ndest) then
                  call abortmp('partmcsl unpack: arrival_partition slot overflow.')
                endif
                arrival_partition%nsrc(k, cj, ie)                  = slot
                arrival_partition%src_gid(slot, k, cj, ie)         = src_elem_gid
                arrival_partition%src_subcell(slot, k, cj, ie)     = ci
                arrival_partition%src_frac(slot, k, cj, ie)        = frac
                arrival_partition%src_static_area(slot, k, cj, ie) = src_area_ci
                arrival_partition%src_area_advected(slot, k, cj, ie) = src_area_advected_ci
                arrival_partition%src_lneighbor(slot, k, cj, ie)   = l_local
              endif
            enddo
          enddo
        enddo
      enddo
    enddo

    ! Self-arrivals: walk each owned ie's own src_partition and inject records
    ! whose destination is ie itself.  These would otherwise be missed because
    ! ghost exchange has no self-edge.  src_lneighbor=0 flags "self": consumers
    ! read q from local pg_q rather than from the halo.
    do ie = nets, nete
      do k = 1, nlev
        do ci = 1, nphys_cell_per_elem
          do d = 1, src_partition%ndest(k, ci, ie)
            call decode_local_dest_idx( &
                src_partition%dest_cell_idxs(d, k, ci, ie), in_dest, ci_dest)
            if (fv_mesh%elem_global_id(1, in_dest, ie) /= elem(ie)%GlobalID) cycle
            cj   = ci_dest
            slot = arrival_partition%nsrc(k, cj, ie) + 1
            if (slot > max_ndest) then
              call abortmp('partmcsl unpack: arrival_partition slot overflow (self).')
            endif
            arrival_partition%nsrc(k, cj, ie)                = slot
            arrival_partition%src_gid(slot, k, cj, ie)       = elem(ie)%GlobalID
            arrival_partition%src_subcell(slot, k, cj, ie)   = ci
            arrival_partition%src_frac(slot, k, cj, ie)      = &
                src_partition%dest_portions(d, k, ci, ie)
            ! Static (Eulerian) source cell area; see pack_payload/pack side
            ! for the divergent-flow rationale.
            arrival_partition%src_static_area(slot, k, cj, ie) = &
                fv_mesh%subcell_area(ci, fv_mesh%my_elem_local_idx(ie), ie)
            ! Lagrangian advected area for tiling diagnostic; local self src.
            arrival_partition%src_area_advected(slot, k, cj, ie) = &
                src_partition%src_area(k, ci, ie)
            arrival_partition%src_lneighbor(slot, k, cj, ie) = 0
          enddo
        enddo
      enddo
    enddo
  end subroutine partmcsl_unpack_arrival_partition

  ! Top-level driver: pack -> ghost_exchangeVfull -> unpack.
  subroutine partmcsl_exchange_source_partition(par, ithr, elem, nets, nete)
    type(parallel_t), intent(in)    :: par
    integer,          intent(in)    :: ithr, nets, nete
    type(element_t),  intent(in)    :: elem(:)

    if (.not. ghostbuf_initialized) then
      call abortmp('partmcsl_exchange_source_partition: ghost buffer not initialized.')
    endif
    call t_startf('partmcsl_exchange_src_partition')
    call partmcsl_pack_source_partition(elem, nets, nete)
    call ghost_exchangeVfull(par, ithr, partmcsl_ghostbuf)
    call partmcsl_unpack_arrival_partition(elem, nets, nete)
    call t_stopf('partmcsl_exchange_src_partition')
  end subroutine partmcsl_exchange_source_partition

  ! Pack pg_q(:, k, :, ie) into a flat 1D buffer sized pmcsl_q_ghost_slot.
  ! Layout: payload((t-1)*nphys_cell_per_elem + ci) = pg_q(ci, k, t, ie)
  !   for ci = 1..nphys_cell_per_elem and t = 1..pmcsl_nq.
  subroutine pack_q_payload(pg_q, ie, k, payload)
    real(real_kind), intent(in)  :: pg_q(:,:,:,:)
    integer,         intent(in)  :: ie, k
    real(real_kind), intent(out) :: payload(pmcsl_q_ghost_slot)
    integer :: ci, t

    payload = zero
    do t = 1, pmcsl_nq
      do ci = 1, nphys_cell_per_elem
        payload((t-1)*nphys_cell_per_elem + ci) = pg_q(ci, k, t, ie)
      enddo
    enddo
  end subroutine pack_q_payload

  ! For each owned ie, pack its q payload into every neighbor slot in the q
  ! ghost buffer for every vertical level.  Mirrors partmcsl_pack_source_partition.
  subroutine partmcsl_pack_q_halo(pg_q, elem, nets, nete)
    real(real_kind), intent(in) :: pg_q(:,:,:,:)
    type(element_t), intent(in) :: elem(:)
    integer,         intent(in) :: nets, nete
    real(real_kind) :: payload(pmcsl_q_ghost_slot)
    integer :: ie, k, l_local, l, is

    do ie = nets, nete
      do k = 1, nlev
        call pack_q_payload(pg_q, ie, k, payload)
        do l_local = 1, elem(ie)%desc%actual_neigh_edges
          l  = elem(ie)%desc%loc2buf(l_local)
          is = elem(ie)%desc%putmapP_ghost(l)
          partmcsl_q_ghostbuf%buf(:, :, k, is) = &
              reshape(payload, (/ pmcsl_q_ghost_np, pmcsl_q_ghost_nhc + 1 /))
        enddo
      enddo
    enddo
  end subroutine partmcsl_pack_q_halo

  ! Unpack q ghost buffer into q_halo(:, :, :, l_local, je).  Self values are
  ! NOT in the halo (no self-edge in ghost exchange); consumers read those
  ! directly from local pg_q.
  subroutine partmcsl_unpack_q_halo(elem, nets, nete)
    type(element_t), intent(in) :: elem(:)
    integer,         intent(in) :: nets, nete
    real(real_kind) :: payload(pmcsl_q_ghost_slot)
    integer :: ie, k, l_local, l, is, ci, t

    do ie = nets, nete
      do l_local = 1, elem(ie)%desc%actual_neigh_edges
        l  = elem(ie)%desc%loc2buf(l_local)
        is = elem(ie)%desc%getmapP_ghost(l)
        do k = 1, nlev
          payload = reshape(partmcsl_q_ghostbuf%buf(:, :, k, is), &
                            (/ pmcsl_q_ghost_slot /))
          do t = 1, pmcsl_nq
            do ci = 1, nphys_cell_per_elem
              q_halo(ci, t, k, l_local, ie) = payload((t-1)*nphys_cell_per_elem + ci)
            enddo
          enddo
        enddo
      enddo
    enddo
  end subroutine partmcsl_unpack_q_halo

  ! Top-level driver: pack -> ghost_exchangeVfull -> unpack.
  subroutine partmcsl_exchange_q_halo(par, ithr, pg_q, elem, nets, nete)
    type(parallel_t), intent(in) :: par
    integer,          intent(in) :: ithr, nets, nete
    real(real_kind),  intent(in) :: pg_q(:,:,:,:)
    type(element_t),  intent(in) :: elem(:)

    if (.not. q_ghostbuf_initialized) then
      call abortmp('partmcsl_exchange_q_halo: q ghost buffer not initialized.')
    endif
    call t_startf('partmcsl_exchange_q_halo')
    call partmcsl_pack_q_halo(pg_q, elem, nets, nete)
    call ghost_exchangeVfull(par, ithr, partmcsl_q_ghostbuf)
    call partmcsl_unpack_q_halo(elem, nets, nete)
    call t_stopf('partmcsl_exchange_q_halo')
  end subroutine partmcsl_exchange_q_halo

  ! Step forward: phase A (advect + calc_src_partition per ie,k), phase B
  ! (exchange src_partition -> arrival_partition AND exchange q halo), phase C
  ! (per-cell mixing-ratio update using arrival_partition + halo).
  !
  ! pg_q is the partmcsl-advected tracer state on the FV grid; for dcmip 2012
  ! test 1.1 this is pg_data%q(:, :, 5:7, :).  Eventually this signature will
  ! change to accept a particle-payload-shaped state.
  subroutine partmcsl_step_forward(par, ithr, elem, dt, nets, nete, tl, pg_q)
    type(parallel_t),     intent(in)    :: par
    integer,              intent(in)    :: ithr
    type (element_t)     , intent(inout) :: elem(:)
    real(kind=real_kind) , intent(in   ) :: dt   ! time step size
    integer              , intent(in   ) :: nets ! thread starting element idx in [1,nelemd]
    integer              , intent(in   ) :: nete ! thread ending element idx in [1,nelemd]
    type (TimeLevel_t)   , intent(in   ) :: tl
    real(real_kind)      , intent(inout) :: pg_q(:, :, :, :)
        ! (nphys_cell_per_elem, nlev, pmcsl_nq, nelemd) -- partmcsl's tracers
    ! local variables
    type(cartesian3D_t) :: advected_pts(nverts, nphys_cell_per_elem)
    integer :: ie, je, k, ci, cj, d
    integer :: src_ci, l_loc
    real(real_kind) :: frac, a_src_static, air_mass_recv, contribution
    real(real_kind), allocatable :: q_new(:,:,:,:)

    if (size(pg_q, 3) /= pmcsl_nq) then
      call abortmp('partmcsl_step_forward: pg_q tracer count != pmcsl_nq.')
    endif

    !-----------------------------------------------------------
    ! Phase A: step 1 (advect) + step 2 (calc_src_partition).
    !-----------------------------------------------------------
    do ie = nets, nete
      do k = 1, nlev
        call t_startf('partmcsl_fwd_advection')
        !   elem%derived%vstar stores the velocity at the beginning of the tracer time step, t0
        !   elem(ie)%state%v(:,:,:,:,tl%np1) stores v at t1
        call partmcsl_fwd_advection(advected_pts, elem(ie)%derived%vstar(:,:,:,k), &
          elem(ie)%state%v(:,:,:,k,tl%np1), fv_mesh, elem, ie, dt)
        call t_stopf('partmcsl_fwd_advection')

        ! Record the advected-subcell sphere-triangle area for each ci at this
        ! (ie, k).  Same formula the C++ calc_src_partition uses internally
        ! (partmcsl.cpp:105-110); we recompute here on the Fortran side so we
        ! can propagate it through the exchange to the arrival partition
        ! without changing the C++ signature.  Under non-divergent flow this
        ! equals fv_mesh%subcell_area(ci, self, ie) up to forward-Euler
        ! sphere-drift.
        do ci = 1, nphys_cell_per_elem
          src_partition%src_area(k, ci, ie) = &
              tri_area(advected_pts(1, ci), advected_pts(2, ci), advected_pts(3, ci)) + &
              tri_area(advected_pts(1, ci), advected_pts(3, ci), advected_pts(4, ci))
        enddo

        call t_startf('partmcsl_calc_src_partition')
        call calc_src_partition(ie, nelemd, fv_mesh%nneighbors(ie), &
             fv_mesh%my_elem_local_idx(ie), &
             k, nlev, fv_mesh%points, fv_mesh%subcell_area, advected_pts, &
             src_partition%ndest, &
             src_partition%dest_cell_idxs, src_partition%dest_portions)
        call t_stopf('partmcsl_calc_src_partition')
      enddo
    enddo

    !-----------------------------------------------------------
    ! Phase B: exchanges -- collective.  Populate arrival_partition
    ! (full-stencil source records) and q_halo (neighbor q values).
    !-----------------------------------------------------------
    call partmcsl_exchange_source_partition(par, ithr, elem, nets, nete)
    call partmcsl_exchange_q_halo(par, ithr, pg_q, elem, nets, nete)

    !-----------------------------------------------------------
    ! Phase C: step 3 -- per-cell mixing-ratio update.
    !
    ! ARRIVAL-TILING FORMULATION.  Each source cell si carries a Lagrangian
    ! parcel of AIR MASS M_air(si) = rho_src(si) * a_src(si), unchanged along
    ! the parcel's trajectory.  Because mixing ratio q is Lagrangian-invariant
    ! (D q / D t = 0 for a passive tracer, holds under compressible flow too),
    ! the parcel also carries its source mixing ratio q_src(si) unchanged.
    !
    ! Source-normalized fractions src_frac(si -> dj) split each parcel among
    ! destination cells geometrically; sum_dj src_frac(si -> dj) = 1 exactly.
    ! The destination cell's air mass at time n+1 is
    ! the sum of the air-mass parcels that landed in it -- the new mixing
    ! ratio at dj is a MASS-WEIGHTED AVERAGE of the source mixing ratios:
    !
    !     air_mass_recv(dj) = sum_si M_air(si) * src_frac(si -> dj)
    !     q_new(dj)         = sum_si q_src(si) * M_air(si) * src_frac(si -> dj)
    !                        / air_mass_recv(dj)
    !
    ! Two exact properties, both provable given sum_dj src_frac = 1:
    !   (1) POINTWISE CONSTANT PRESERVATION: q_src == q_c constant everywhere
    !       => q_new == q_c at every dj (numerator = q_c * denominator).
    !   (2) EXACT GLOBAL TRACER MASS CONSERVATION:
    !         sum_dj q_new(dj) * air_mass_recv(dj)
    !            = sum_dj sum_si q_src(si) * M_air(si) * src_frac(si -> dj)
    !            = sum_si q_src(si) * M_air(si) * [sum_dj src_frac(si -> dj)]
    !            = sum_si q_src(si) * M_air(si)   [initial total tracer mass]
    !       Both hold under arbitrary flow -- divergent or not, and independent
    !       of any forward-Euler drift in the src_frac calculation.  The
    !       arrival-tiling divisor is what makes this work: it uses the SAME
    !       parcel-summed metric as the numerator, so any per-parcel weight
    !       error cancels top-and-bottom.
    !
    ! For DCMIP 1-1 with prescribed ps = p0, rho_src is spatially uniform per
    ! level, so rho_src cancels in the ratio and the effective per-source
    ! weight is a_src(si) * src_frac(si -> dj).  For truly divergent flows
    ! where rho varies horizontally at a level, pack rho_src into the exchange
    ! payload alongside a_src and weight by rho_src(si) * a_src(si).
    !
    ! Where to find rho_src for the general case: at the start of the tracer
    ! time step, elem(ie)%derived%dp(:,:,:) holds dp3d(n0) -- a snapshot taken
    ! by set_tracer_transport_derived_values in prim_driver_base.F90.  Project
    ! that to the FV grid with gfr_g2f_scalar (as partmcsl_vertical_step does
    ! at line ~1447 for the time-(n+1) dp_lagr), permute to PARTMCSL CI, and
    ! pack alongside a_src.  Density factor (g * dz) cancels in the arrival-
    ! tiling ratio at a single level, so only dp_src_n is needed -- no need
    ! to divide by g or Delta z explicitly.
    !
    ! Prior formulations used a fixed a_dst(dj) as the divisor.  That form is
    ! only conservative in the (a_src, a_dst) integral pair and fails
    ! pointwise constant preservation the moment the parcel geometry drifts
    ! from exact tiling.  It also required the fv_mesh area metric to agree
    ! per-cell with whatever metric the surrounding SL/gfr pipeline uses,
    ! which it does not in general.  The arrival-tiling divisor sidesteps
    ! both issues.
    !
    ! q_src is local pg_q if src_lneighbor == 0 (self), else q_halo at the
    ! recorded local neighbor index.  Writes go through a temp array because
    ! pg_q reads at (src_ci, k, :, je) overlap with the pending writes at
    ! (cj, k, :, je) for different cj at the same je.
    !-----------------------------------------------------------
    call t_startf('partmcsl_step3_move')
    allocate(q_new(nphys_cell_per_elem, nlev, pmcsl_nq, nets:nete))
    q_new = zero
    do je = nets, nete
      do k = 1, nlev
        do cj = 1, nphys_cell_per_elem
          air_mass_recv = zero
          do d = 1, arrival_partition%nsrc(k, cj, je)
            src_ci       = arrival_partition%src_subcell(d, k, cj, je)
            frac         = arrival_partition%src_frac(d, k, cj, je)
            a_src_static = arrival_partition%src_static_area(d, k, cj, je)
            l_loc        = arrival_partition%src_lneighbor(d, k, cj, je)
            ! Parcel air-mass contribution to this destination.  Uniform-rho
            ! assumption: rho cancels top-and-bottom in the arrival-tiling
            ! ratio.  For rho-varying flows, multiply by rho_src(si) here
            ! (packed alongside a_src) and in air_mass_recv accumulation.
            ! TODO: We ignore rho issues for now, since we're only using tracer transport
            ! as a check to make sure we've implemented source->destination mass fraction
            ! mappings correctly.  All actual tracer transport will still be computed by
            ! the models' Interpolation Semi-Lagrangian scheme, ISLET.
            contribution = frac * a_src_static
            if (l_loc == 0) then
              ! self: read q from local pg_q
              q_new(cj, k, :, je) = q_new(cj, k, :, je) &
                                    + contribution * pg_q(src_ci, k, :, je)
            else
              ! foreign or local-non-self: read q from halo
              q_new(cj, k, :, je) = q_new(cj, k, :, je) &
                                    + contribution * q_halo(src_ci, :, k, l_loc, je)
            endif
            air_mass_recv = air_mass_recv + contribution
          enddo
          ! Arrival-tiling divisor: total air mass landed at this dst.
          ! Zero would mean the destination cell received no advected parcel
          ! coverage at all -- a red flag that the fv_mesh halo stencil is
          ! too small for the CFL of the flow.
          if (air_mass_recv <= zero) then
            call abortmp('partmcsl step 3: no parcels landed at destination; halo stencil too small?')
          endif
          q_new(cj, k, :, je) = q_new(cj, k, :, je) / air_mass_recv
        enddo
      enddo
    enddo
    pg_q(:, :, :, nets:nete) = q_new(:, :, :, nets:nete)
    deallocate(q_new)
    call t_stopf('partmcsl_step3_move')

#ifdef PARTMCSL_DIAG_TILING
    ! Diagnostic: measure how well the advected parcels tile each destination
    ! cell.  One line per tracer time step from masterproc; grep the log for
    ! 'PARTMCSL_DIAG_TILING' to extract the time series.
    call partmcsl_report_tiling(par_to_hybrid_shim(par, ithr), tl%nstep, nets, nete)
#endif
  end subroutine partmcsl_step_forward

#ifdef PARTMCSL_DIAG_TILING
  ! Local shim so we can build a minimal hybrid_t inside step_forward without
  ! plumbing hybrid all the way in.  hybrid%par is what MPI_Allreduce needs
  ! and hybrid%ithr / hybrid%masterthread gate the print.
  function par_to_hybrid_shim(par, ithr) result(hyb)
    use hybrid_mod, only: hybrid_t, hybrid_create
    type(parallel_t), intent(in) :: par
    integer,          intent(in) :: ithr
    type(hybrid_t) :: hyb
    hyb = hybrid_create(par, ithr, 1)
  end function par_to_hybrid_shim
#endif
 
  subroutine partmcsl_fwd_advection(acart, vt0, vt1, fvm, elem, ie, dt)
    type(cartesian3D_t), intent(out) :: acart(4,4)  ! output: cartesian coordinates of advected fv cell corners ; shared corners are duplicated -- could be changed later.
    real(kind=real_kind), intent(in) :: vt0(np, np, 2) ! input: spherical coordinate velocity components at beginning of tracer time step
    real(kind=real_kind), intent(in) :: vt1(np, np, 2) ! input: spherical coordinate velocity components at end of tracer time step
    type(local_fv_mesh_t), intent(in) :: fvm
    type(element_t), intent(in) :: elem(:)
    integer, intent(in) :: ie
    real(kind=real_kind), intent(in) :: dt
    !
    ! local variables
    !    
    real(kind=real_kind) :: uxyz0(3,4), uxyz1(3,4), uxyzhalf(3,4)
    type(cartesian3D_t) :: adv_corners(4)
    type(spherical_polar_t) :: p_sph
    integer :: i, ci, cj, vi, facenum
    real(kind=real_kind) :: a, b
    
    !--------------------------------------------
    ! Step 1: Advect element forward.
    !--------------------------------------------
    ! gather velocity at element corners
    do vi=1,4
      call ij_idx_from_corner_idx(ci, cj, vi)
      ! convert velocity from lat/lon to cartesian 3D
      ! see cube_mod.F90 vec_sphere2cart and sl_advection.F90 subroutine ALE_departure_from_gll 
      ! for explanation of this dot product      
      do i=1,3
        uxyz0(i,vi) = sum(elem(ie)%vec_sphere2cart(ci,cj,i,:) * vt0(ci, cj, :))
        uxyz1(i,vi) = sum(elem(ie)%vec_sphere2cart(ci,cj,i,:) * vt1(ci, cj, :))
      enddo
    enddo
    uxyzhalf = half * (uxyz0 + uxyz1)    
    ! 
    ! We use velocity data at both time points, u(x0, t0) and u(x0, t1).
    ! However, since a simple temporal midpoint doesn't account
    ! for motion along the trajectory (note both velocities are evaluated at x0), 
    ! we don't expect anything better than first order. 
    !
    do vi=1,4
      call ij_idx_from_corner_idx(ci, cj, vi)
      adv_corners(vi) = change_coordinates(elem(ie)%spherep(ci,cj))
      adv_corners(vi)%x = adv_corners(vi)%x + dt * uxyzhalf(1,vi)/rearth
      adv_corners(vi)%y = adv_corners(vi)%y + dt * uxyzhalf(2,vi)/rearth
      adv_corners(vi)%z = adv_corners(vi)%z + dt * uxyzhalf(3,vi)/rearth
    enddo
    
    !--------------------------------------------
    ! Step 2: Reconstruct advected subcell points from advected element corners
    !--------------------------------------------
    do ci = 1, 4 ! loop over subcells in element
      do vi = 1, 4 ! loop over vertices in subcell
        call ref_coords_ab(a, b, ci-1, vi-1) ! ref_coords_ab uses 0-based indexing
        p_sph = ref2sphere(a, b, adv_corners, cubed_sphere_map, elem(ie)%corners, facenum, acart(vi, ci))
      enddo
    enddo
    
  end subroutine partmcsl_fwd_advection

  !=====================================================================
  ! Vertical transport step (column-local; PPM remap via vertremap_base).
  !
  ! the dynamics has  already constructed the midpoint-Lagrangian floating-level thickness
  ! in elem%state%dp3d(:,:,:,tl%np1). For DCMIP transport testing,
  ! enable the midpoint_eta_dot_dpdn flag enabled in test_mod,  via set_prescribed_wind's
  ! Lagrangian branch (test_mod.F90:336-343).  
  !
  ! Use dp directly here, the same way the SL tracer path consumes
  ! elem%derived%divdp (= dp_star from calc_vertically_lagrangian_levels)
  ! in sl_vertically_remap_tracers (sl_advection.F90:1241).  This makes
  ! the vertical step 2nd-order in time, with no
  ! partmcsl-local eta_dot caching needed.
  !
  ! dp3d is sampled at FV cell centers by delegating to gllfvremap's
  ! gfr_g2f_scalar -- sphere-area-weighted FV cell mean of the GLL
  ! polynomial, using the cubed-sphere Jacobian.  Because dp is a density
  ! (mass per unit area), the sphere-area mean preserves per-column mass
  ! on the FV grid.  gfr_init must have been called upstream
  ! (dcmip12_wrapper.F90 does this for the partmcsl tests).
  !=====================================================================

  ! Column-local vertical transport for the partmcsl tracers.  For each
  ! owned (ie, ci) column:
  !   1. Sample dp3d(:,:,:,tl%np1) directly at the FV cell center as
  !      the Lagrangian source thickness dp_lagr.
  !   2. Compute p_s(t^{n+1}) from the Lagrangian column,
  !      ps = hyai(1)*ps0 + sum(dp_lagr), and build the Eulerian
  !      destination thickness dp_dst from the hybrid coords.
  !      state%ps_v(np1) is not usable here: vertical_remap writes it only
  !      after prim_step returns, so at this point it is stale.
  !   3. Build the vertical mass-fraction partition s(l, k) (the paper's
  !      s^V_kl).  partmcsl_vertical_partition aborts if the two column
  !      masses disagree or if any source's fractions do not sum to 1.
  !   4. Convert mixing ratio to source-cell mass Qdp = pg_q * dp_lagr.
  !      pg_q is the Lagrangian-preserved mixing ratio; its physical
  !      mass in the Lagrangian cell is pg_q * dp_lagr (compressed
  !      cells carry proportionally less mass at the same q).
  !   5. Remap Qdp from dp_lagr to dp_dst:
  !        default: remap1 with alg=vert_remap_q_alg (PPM) -- same kernel
  !          and algorithm choice as the SL tracer path;
  !        PARTMCSL_VERT_FRAC_REMAP: piecewise-constant remap from the
  !          fractions, Qdp_new(l) = Sum_k s(l, k) * Qdp(k).  This is the
  !          operator particles will be sampled from (first order).
  !   6. Convert back to mixing ratio: pg_q = Qdp / dp_dst.
  !
  ! TODO: when the dcmip2012_test1_1 hard-coding is removed and partmcsl
  ! runs against real dynamics, the source of dp_lagr must change:
  !   - Lagrangian dynamics, general case: sl_advection's
  !     calc_vertically_lagrangian_levels writes dp_star to
  !     elem%derived%divdp (sl_advection.F90:506-507); consume it from
  !     there, as sl_vertically_remap_tracers does (sl_advection.F90:1241).
  !   - Eulerian dynamics (dt_remap_factor == 0): dp3d does not evolve
  !     and there is no analog dp_star.  A different source is needed
  !     -- either elem%derived%eta_dot_dpdn (after the dynamics
  !     inner-loop eta_ave_w accumulation completes) or a local
  !     midpoint cache of eta_dot_dpdn_prescribed.  See
  !     partmcsl_vertical_midpoint_handoff.md Appendix A.
  subroutine partmcsl_vertical_step(elem, hvcoord, dt, nets, nete, tl, pg_q)
    type(element_t),   intent(in)    :: elem(:)
    type(hvcoord_t),   intent(in)    :: hvcoord
    real(real_kind),   intent(in)    :: dt
    integer,           intent(in)    :: nets, nete
    type(TimeLevel_t), intent(in)    :: tl
    real(real_kind),   intent(inout) :: pg_q(:, :, :, :)

    real(real_kind) :: ps_fv
    ! gfr_g2f_scalar output buffer (gllfvremap flat cell order)
    real(real_kind) :: dp_lagr_fv_gfr(nphys_cell_per_elem, nlev)
    real(real_kind) :: p_dst(nlevp)
    real(real_kind) :: dp_dst(1, 1, nlev), dp_lagr(1, 1, nlev)
    real(real_kind) :: Qdp(1, 1, nlev, pmcsl_nq)
    ! s(l, k) is nlev x nlev: allocatable to keep it off the stack.
    real(real_kind), allocatable :: s(:, :)
    integer :: ie, ci, k, t

    if (size(pg_q, 3) /= pmcsl_nq) then
      call abortmp('partmcsl_vertical_step: pg_q tracer count != pmcsl_nq.')
    endif

    call t_startf('partmcsl_vertical_step')
    allocate(s(nlev, nlev))
    do ie = nets, nete
      ! Lagrangian dp at FV cell centers, per level.  dp3d(:,:,:,tl%np1)
      ! is the floating-level thickness written by set_prescribed_wind
      ! (test_mod.F90:340-343); with midpoint_eta_dot_dpdn = .true. it
      ! carries the time-midpoint eta_dot, giving a 2nd-order dp_lagr.
      call gfr_g2f_scalar(ie, elem(ie)%metdet, &
                          elem(ie)%state%dp3d(:,:,:,tl%np1), dp_lagr_fv_gfr)

      do ci = 1, nphys_cell_per_elem
        do k = 1, nlev
          dp_lagr(1, 1, k) = dp_lagr_fv_gfr(gfr_to_partmcsl_ci(ci), k)
          if (dp_lagr(1, 1, k) <= 0) then
            call abortmp('partmcsl vertical: nonpositive dp_lagr; reduce dt or check dp3d.')
          endif
        enddo

        ! p_s(t^{n+1}) from the Lagrangian column, so both columns hold
        ! the same mass by construction.
        ps_fv = hvcoord%hyai(1) * hvcoord%ps0 + sum(dp_lagr(1, 1, :))
        do k = 1, nlevp
          p_dst(k) = hvcoord%hyai(k) * hvcoord%ps0 + hvcoord%hybi(k) * ps_fv
        enddo
        do k = 1, nlev
          dp_dst(1, 1, k) = p_dst(k+1) - p_dst(k)
        enddo

        ! Always built, so the column-mass and sum-to-one checks run
        ! every step in both remap modes.
        call partmcsl_vertical_partition(dp_lagr(1, 1, :), dp_dst(1, 1, :), s)

        do t = 1, pmcsl_nq
          do k = 1, nlev
            ! Physical mass in Lagrangian cell = mixing ratio * Lagrangian
            ! thickness.  pg_q is Lagrangian-preserved (the parcel carries
            ! its mixing ratio unchanged under the wind), so its mass in
            ! the cell of thickness dp_lagr is pg_q * dp_lagr.  Using
            ! dp_dst here inflated mass in compression zones (Q5 peak
            ! overshoot ~1.19 in the VT test); this matches
            ! sl_advection.F90:448 (Qdp = Q * dp3d[np1]=dp_lagr).
            Qdp(1, 1, k, t) = pg_q(ci, k, t, ie) * dp_lagr(1, 1, k)
          enddo
        enddo

#ifdef PARTMCSL_VERT_FRAC_REMAP
        do t = 1, pmcsl_nq
          Qdp(1, 1, :, t) = matmul(s, Qdp(1, 1, :, t))
        enddo
#else
        call remap1(Qdp, 1, pmcsl_nq, dp_lagr, dp_dst, vert_remap_q_alg)
#endif

        do t = 1, pmcsl_nq
          do k = 1, nlev
            pg_q(ci, k, t, ie) = Qdp(1, 1, k, t) / dp_dst(1, 1, k)
          enddo
        enddo
      enddo
    enddo
    deallocate(s)
    call t_stopf('partmcsl_vertical_step')
  end subroutine partmcsl_vertical_step

  ! Geometric mass-transfer partition for the vertical step.  Column-local,
  ! independent of tracer profile and of PPM/limiter.  s(l, k) is the
  ! fraction of the air mass in Lagrangian layer k at t^n that lands inside
  ! Eulerian destination layer l at t^{n+1}.  Columns of s (fixed k) sum
  ! to 1 when the column endpoints match (sum(dp_lagr) = sum(dp_dst)),
  ! and the overlaps arriving in each destination tile it exactly.  All
  ! three properties are checked here and violations abort.
  !
  ! This is the vertical mirror of the horizontal arrival-tiling
  ! src_frac(si -> dj); use it wherever an aerosol-particle payload needs
  ! to know which destination layer(s) a source-layer parcel arrives in.
  ! partmcsl_vertical_step uses it for the gridded tracers when built with
  ! PARTMCSL_VERT_FRAC_REMAP; the default PPM remap (remap1) redistributes
  ! subgrid mass and does NOT use these fractions.
  !
  ! Two-pointer sweep on cumulative pressure; O(nlev) total work per call
  ! (each source overlaps ~1-3 destinations in practice).
  subroutine partmcsl_vertical_partition(dp_lagr, dp_dst, s)
    real(real_kind), intent(in)  :: dp_lagr(nlev)
    real(real_kind), intent(in)  :: dp_dst(nlev)
    real(real_kind), intent(out) :: s(nlev, nlev)
    ! Column masses agree to roundoff when ps comes from sum(dp_lagr).
    real(real_kind), parameter :: column_mass_tol = 1.0e-12_real_kind
    ! Looser than column_mass_tol: a column-mass mismatch at that tolerance
    ! shows up in the bottom source's sum divided by its (small) dp_lagr.
    real(real_kind), parameter :: frac_sum_tol = 1.0e-8_real_kind
    real(real_kind) :: P_lagr(nlevp), P_dst(nlevp)
    ! arrived(l) = Sum_k overlap(l, k), the pressure thickness landing in l
    real(real_kind) :: arrived(nlev), overlap
    integer :: k, l, l_start

    P_lagr(1) = zero
    P_dst(1)  = zero
    do k = 1, nlev
      if (dp_lagr(k) <= zero) then
        call abortmp('partmcsl_vertical_partition: nonpositive dp_lagr.')
      endif
      if (dp_dst(k) <= zero) then
        call abortmp('partmcsl_vertical_partition: nonpositive dp_dst.')
      endif
      P_lagr(k+1) = P_lagr(k) + dp_lagr(k)
      P_dst(k+1)  = P_dst(k)  + dp_dst(k)
    enddo

    if (abs(P_dst(nlevp) - P_lagr(nlevp)) / P_lagr(nlevp) > column_mass_tol) then
      write(iulog,*) 'partmcsl_vertical_partition: column mass Lagrangian ', &
        P_lagr(nlevp), ' Eulerian ', P_dst(nlevp)
      call abortmp('partmcsl_vertical_partition: Lagrangian and Eulerian column masses differ.')
    endif

    s = zero
    arrived = zero
    l_start = 1
    do k = 1, nlev
      do l = l_start, nlev
        if (P_dst(l+1) <= P_lagr(k)) then
          ! Destination l ends at or below source k's start.  Sources are
          ! monotone-increasing in cumulative pressure, so dst l cannot
          ! overlap any future source either -- retire it from the sweep.
          l_start = l + 1
          cycle
        endif
        if (P_dst(l) >= P_lagr(k+1)) exit  ! all further l are above source k
        overlap = min(P_lagr(k+1), P_dst(l+1)) - max(P_lagr(k), P_dst(l))
        s(l, k) = overlap / dp_lagr(k)
        arrived(l) = arrived(l) + overlap
      enddo
    enddo

    ! Sum_l s(l, k) = 1 for every source layer k (paper assertion (c)).
    do k = 1, nlev
      if (abs(sum(s(:, k)) - one) > frac_sum_tol) then
        write(iulog,*) 'partmcsl_vertical_partition: total frac = ', sum(s(:, k)), &
          ' at source level k = ', k
        call abortmp('partmcsl_vertical_partition: source fractions do not sum to 1.')
      endif
    enddo

    ! Sum_k overlap(l, k) / dp_dst(l) = 1 for every destination layer l
    ! (paper assertion (d)): arrivals tile each Eulerian layer.
    do l = 1, nlev
      if (abs(arrived(l) / dp_dst(l) - one) > frac_sum_tol) then
        write(iulog,*) 'partmcsl_vertical_partition: arrived / dp_dst = ', &
          arrived(l) / dp_dst(l), ' at destination level l = ', l
        call abortmp('partmcsl_vertical_partition: arrivals do not tile the destination layer.')
      endif
    enddo
  end subroutine partmcsl_vertical_partition

end module partmcsl_advection_mod