{
	inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

	outputs = { self, nixpkgs, ... } @ inputs:
	let
		system = "x86_64-linux";
		pkgs = import nixpkgs { inherit system; };
	in {
		devShells.${system}.default = pkgs.mkShell rec {
			packages = with pkgs; [
				#inputs.futhark.packages.${system}.futhark
				# opencl-headers ocl-icd # for opencl
				rocmPackages.clr # for opencl & hip
				#ispc # for ispc
			];
		};
	};
}
