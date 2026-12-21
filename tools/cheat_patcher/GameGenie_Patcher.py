# Game Genie patcher for NES games: Made by Imad (IMaster) Barakat 🇵🇸
# Syntax inspired by Al Sweigart's (Automate The Boring Stuff with Python)
# How it works:
#   Step 1: Convert Passcode into Binary using specific combination
#   Step 2: Decode Binary into 3 hex addresses
#   Step 3: Apply addresses and hex modification to ROM
# How to use it:
#   1. Upload clean ROM of .nes game to use
#   2. Specify ROM's title (case sensitive)
#   3. input game genie codes (not case sensitive, use spaces to seperate codes)
#   4. Run script, be patient if it delays for a bit
#   5. Recieve and Download modded ROM, and enjoy! 🎮

#Instead of typing the real alphabet, these letters prevent spotting a pattern
#It's important to not see a pattern, so you don't hack important stuff
alphabet = 'APZLGITYEOXUKSVN'

rom_name = input("ROM name: >").removesuffix(".nes")
mod_name = input("Modded ROM name (optional): >").removesuffix(".nes").lower().strip()
if mod_name == "":
    mod_name = f"modded_{rom_name}"
passcodes = input("Passcodes: >").upper().replace("-", "").split()

class InvalidPasscodeError(Exception):
    pass
    
def convert(password):
    try:
        if len(password) not in (6, 8):
                raise InvalidPasscodeError("Invalid Passcode Range")
        for c in password:
            if c not in alphabet:
                raise InvalidPasscodeError("Invalid Combination")
        
        #ROM data typically starts at $8000       
        # Step 1
        #Converts the password into a list of 4bit strings
        s = [f"{alphabet.index(c):04b}" for c in password]
        
        # Step 2
        #Creates the address byte
        addressBin = (
            ("1" + s[3][1:]) #forces top bit
            + (s[4][0] + s[5][1:])
            + (s[1][0] + s[2][1:])
            + (s[3][0] + s[4][1:])
            )
        
        address = int(addressBin, 2)
        
        #Creates the replace and compare bytes
        if len(s) == 6: # Values 0-5
            rplbin = (s[0][0] + s[1][1:]) + (s[5][0] + s[0][1:])
            compare = None
        elif len(s) == 8: # Values 0-7
            rplbin = (s[0][0] + s[1][1:]) + (s[7][0] + s[0][1:])
            cmpbin = (s[6][0] + s[7][1:]) + (s[5][0] + s[6][1:])
            compare = int(cmpbin, 2)
        else:
            raise InvalidPasscodeError("How tf did you get here!?")
        replace = int(rplbin, 2)
        print(f"address:{address}, {hex(address)},\n replace value: {replace}, \n compare value: {compare}")
        return address, replace, compare
    except InvalidPasscodeError as err:
        print(f"Error: '{err}' occured")
        return None
        
def patch_rom(Original, Mod, Codes):
    # Step 3
    try:
        ROM = bytearray(open(Original, "rb").read())
    except FileNotFoundError:
        print(f"Error: Could not find '{Original}', make sure it's in the same folder!")
        return
    #Adjust to iNES title
    prg_size = ROM[4] * 0x4000
    for password in Codes: #Applies every code to convert()
        #Find and replace bytes accordingly
        result = convert(password.strip().upper().replace("-", ""))
        if result is None:
            continue
        address, replace, compare = result
        
        if prg_size <= 0x8000:
            #Skip iNES header
            offset = 0x10 + ((address - 0x8000) % prg_size)
            if compare is None or ROM[offset] == compare:
                ROM[offset] = replace
                print(f"Applied {password}: ${address:04X} -> 0x{replace:02X}")
        else:
            for i in range(0x10, 0x10 + prg_size, 0x2000):
                offset = i + (address % 0x2000)
                if compare is None or ROM[offset] == compare:
                    ROM[offset] = replace
                    print(f"Applied {password} at file offset 0x{offset:05X}: -> 0x{replace:02X}")
    open(Mod, "wb").write(ROM)
    print(f"Successfully saved mod at {Mod}!")
if __name__ == "__main__":
    patch_rom(f"{rom_name}.nes",f"{mod_name}.nes",passcodes)
    #There, I did it in exactly 100 lines. Your welcome 😎