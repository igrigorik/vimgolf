# Shared app constants. Keep top-level aliases for legacy specs and callers.
MAX_FILESIZE = 1024 * 10 unless defined?(MAX_FILESIZE)

ADMINS = %w[
  igrigorik
  wolever
  singpolyma
  opello
  josh_triplett
  ujjwol
  gumnos
  federicogalassi
  timvisher
  udioica
  braxler
  sakigw
].freeze unless defined?(ADMINS)
