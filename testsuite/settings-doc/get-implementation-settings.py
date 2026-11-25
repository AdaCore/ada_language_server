import re
import sys

settings = []


text = sys.stdin.read()

# Collect settings from name comparisons and Check_Variable calls.
# Match any line wrapping, but do not cross an Ada statement or declaration.
simple_setting = re.compile(r'\bName\s*=\s*"([^"]+)"')
complex_setting = re.compile(r'\bCheck_Variable\s*\([^;"]*"([^"]+)"\s*,')

for match in simple_setting.findall(text):
    settings.append(match)

for match in complex_setting.findall(text):
    settings.append(match)


settings = sorted(settings)
print("\n".join(settings))
