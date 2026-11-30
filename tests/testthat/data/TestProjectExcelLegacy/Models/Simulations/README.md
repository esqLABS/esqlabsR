The simulation this project references (`Aciclovir.pkml`) is not committed
here. It is the same 7 MB public model the `TestProjectExcel/` fixture
carries, and `.esqlabsR5LegacyProject()` in the convertProjectToV6()
tests copies it in when a test makes a throwaway copy of this project, so
the fixture is runnable in a test without a second copy of the binary in
the repository.
