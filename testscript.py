import subprocess

subprocess.call("Rscript NBA_scraper_script_v2.r", shell=True)
res = subprocess.call("Rscript testscript.r", shell=True)
res