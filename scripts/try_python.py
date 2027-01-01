import json, subprocess, sys

spec = """
-n 10 --mode:m "balanced" --infile:i "*.f90"
.help arg="mode" choices="fast,balanced,accurate"
.help arg="infile" type="file"
"""
res = subprocess.run(["getargs", *sys.argv[1:]], input=spec, text=True,
                     capture_output=True, env={"GETARGS_FORMAT": "json"})
if res.returncode != 0:
    print(res.stdout, end="")
    sys.exit(0 if res.returncode == 2 else res.returncode)

args = json.loads(res.stdout)
print(args["mode"], args["count"], args["infile"], args["unnamed"])
