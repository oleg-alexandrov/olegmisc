# Source this (do not run it) to use the ASP dev build in ~/projects/StereoPipeline/install
# on any of our boxes (l1, mac_arm, neon), including from a non-interactive ssh or a script.
# Sets ISISROOT, PATH, and the PROJ/GDAL data dirs. Without PROJ_DATA, GDAL tools fail
# with "proj_create_from_database: Open of .../share/proj failed" when the env is not
# activated, and ASP dev binaries can fail on planetary datums.

asp_env_dir=""
for d in $HOME/anaconda3/envs/asp_deps $HOME/miniconda3/envs/asp_deps; do
  if [ -d "$d" ]; then
    asp_env_dir=$d
    break
  fi
done

if [ "$asp_env_dir" = "" ]; then
  echo "asp_dev_env.sh: no asp_deps env in ~/anaconda3 or ~/miniconda3" >&2
  return 1 2>/dev/null || exit 1
fi

export ISISROOT=$asp_env_dir
export ISISDATA=$HOME/projects/isis3data
export PATH=$HOME/projects/StereoPipeline/install/bin:$asp_env_dir/bin:$PATH
export PROJ_DATA=$asp_env_dir/share/proj
export PROJ_LIB=$asp_env_dir/share/proj
export GDAL_DATA=$asp_env_dir/share/gdal

if [ ! -f "$PROJ_DATA/proj.db" ]; then
  echo "asp_dev_env.sh: missing $PROJ_DATA/proj.db" >&2
  return 1 2>/dev/null || exit 1
fi
