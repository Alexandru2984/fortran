!> Names for players: two words from fixed lists, chosen by number. Nobody can type a name,
!> so there is nothing to moderate and nothing personal to store.
module names
  implicit none
  private
  integer, parameter, public :: N_WORDS = 48, N_NAMES = N_WORDS * N_WORDS
  character(8), parameter, public :: FIRST(N_WORDS) = [character(8) :: &
    'Able', 'Amber', 'Arctic', 'Bold', 'Brave', 'Breezy', 'Bright', 'Brisk', 'Calm', 'Clever', 'Coastal', 'Copper', &
    'Cosmic', 'Curious', 'Distant', 'Eager', 'Early', 'Foggy', 'Frosty', 'Gentle', 'Golden', 'Grand', 'Hazy', 'Humble', &
    'Keen', 'Lively', 'Lucky', 'Lunar', 'Misty', 'Nimble', 'Northern', 'Patient', 'Polar', 'Proud', 'Quick', 'Quiet', &
    'Rapid', 'Silver', 'Snowy', 'Solar', 'Southern', 'Steady', 'Stormy', 'Sunny', 'Swift', 'Tidal', 'Vivid', 'Windy']
  character(10), parameter, public :: SECOND(N_WORDS) = [character(10) :: &
    'Albatross', 'Anchor', 'Aurora', 'Barometer', 'Beacon', 'Breeze', 'Buoy', 'Cirrus', 'Comet', 'Compass', 'Cormorant', &
    'Cumulus', 'Current', 'Curlew', 'Dolphin', 'Eider', 'Falcon', 'Fjord', 'Gannet', 'Glacier', 'Gull', 'Harbour', &
    'Heron', 'Isobar', 'Kestrel', 'Lantern', 'Lighthouse', 'Meridian', 'Monsoon', 'Narwhal', 'Nimbus', 'Osprey', &
    'Otter', 'Petrel', 'Pilot', 'Plover', 'Puffin', 'Rainbow', 'Sailor', 'Seal', 'Sextant', 'Skua', 'Stratus', &
    'Swallow', 'Tern', 'Walrus', 'Whale', 'Zephyr']
  public :: player_name

contains

  !> Name number k, counted from 0; other numbers wrap around.
  pure function player_name(k) result(s)
    integer, intent(in) :: k
    character(:), allocatable :: s
    integer :: m
    m = modulo(k, N_NAMES)
    s = trim(FIRST(m / N_WORDS + 1)) // ' ' // trim(SECOND(mod(m, N_WORDS) + 1))
  end function player_name

end module names
