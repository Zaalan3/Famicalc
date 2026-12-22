from flask import Flask, request, send_file, render_template
import tempfile
import os
from patcher import patch_rom

app = Flask(__name__)

@app.route("/")
def index():
    return render_template("index.html")

@app.route("/patch", methods=["POST"])
def patch():
    romfile = request.files["romfile"]
    outputname = request.form["outputname"].strip()
    codes = request.form["codes"].upper().replace("-", "").split()

    tempdir = tempfile.mkdtemp()

    # Save uploaded ROM
    rom_path = os.path.join(tempdir, "input.nes")
    romfile.save(rom_path)

    # Output path
    mod_path = os.path.join(tempdir, outputname + ".nes")

    # Run your patcher
    patch_rom(rom_path, mod_path, codes)

    # Return patched ROM to user
    return render_template("index.html", logs=logs, download_path=mod_path)

@app.route("/download")
def download():
    path = request.args.get("path")
    return send_file(path, as_attachment=True)


if __name__ == "__main__":
    app.run(debug=True)