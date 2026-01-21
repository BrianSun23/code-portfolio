#Chutes and Ladders Case 
#Author: Brian Sun


#Packages
import numpy as np
import random
import pandas as pd
from collections import Counter
import matplotlib.pyplot as plt
import seaborn as sns

#Board Creation
from datetime import datetime

print(datetime.now())

board = np.arange(0, 101) #each square refrences itself


#Ladders Assignment (9 total)
ladders_ref = dict([
    (1, 38), (4, 14), (9, 31),
    (21, 42), (28, 84), (36, 44),
    (51, 67), (71, 91), (80, 100)
])
for bottom, top in ladders_ref.items():
    board[bottom] = top
ladders = list(ladders_ref.keys())


#Slides Assignment (10 total)
slides_ref = dict([
    (16, 6), (47, 26), (49, 11),
    (56, 53), (62, 19), (64, 60),
    (87, 24), (93, 73), (95, 75), (98, 78)
])
for top, bottom in slides_ref.items():
    board[top] = bottom
slides = list(slides_ref.keys())


#Dice Roll Function
def dice_roll():
    return random.randint(1, 6)


#Playthrough Function
def playthrough():
    currentpos=0 #which space the player is at (start 0)
    spaces=[] #record of what spaces player moved to
    turns=0 # number turns
    laddershit=[] #record of which ladders hit
    slideshit=[] #record of which slides hit
    diceroll=[] #record of dice rolls
    while currentpos<100: 
        move=dice_roll() #roll dice
        diceroll.append(move)
        currentpos+=move #move player
        spaces.append(currentpos)
        turns+=1 
        if currentpos>=100: #endgame condition
            break
        else:
            if currentpos in ladders:
                laddershit.append(currentpos)
            if currentpos in slides:
                slideshit.append(currentpos)
            currentpos=board[currentpos] #move based on board array

    return [turns,laddershit,slideshit,diceroll,spaces]

#Print Diagnostic
play=playthrough()
print("Total # Turns: ")
print(play[0])
print("Dice Rolls Made: ")
print(play[3])
print("Spaces Travelled To: ")
print(play[4])
print("Ladders Used: ")
print(play[1])
print("Slides Used: ")
print(play[2])

#MonteCarlo Function
def mcsim(trials):

    dice_faces  = list(range(1, 7))

    #data frame columns
    cols_run    = ["run", "turns"]
    cols_lad    = [f"l_{k}" for k in ladders]
    cols_sli    = [f"s_{k}"  for k in slides]
    cols_dice   = [f"d_{f}"   for f in dice_faces]
    all_cols    = cols_run + cols_lad + cols_sli + cols_dice

    rows = []

    #playthrough trial runs
    for run in range(1, trials + 1):
        turns, lhit, shit, droll, rp = playthrough()

        lc = Counter(lhit)    # counts per ladder 
        sc = Counter(shit)    # counts per slide 
        dc = Counter(droll)   # counts per roll 

        row = [run, turns]
        row += [lc.get(k, 0) for k in ladders]
        row += [sc.get(k, 0) for k in slides]
        row += [dc.get(f, 0) for f in dice_faces]
        rows.append(row)

    df = pd.DataFrame(rows, columns=all_cols)

    #write to excel for saving results
    df.to_excel("chutes_ladders_sim3run.xlsx", index=False)
    return df

#Calling simulation 
'''
df = mcsim(1000000)

min_turn=df['turns'].min()
print(min_turn)
max_turn=df['turns'].max()
print(max_turn)
'''


# Excel Read

df = pd.read_excel("chutes_ladders_sim2run.xlsx")

# compute stats
mean_turns = df["turns"].mean()
median_turns = df["turns"].median()
mode_turns = df["turns"].mode().iloc[0]

#Plot
plt.figure(figsize=(10, 6))

sns.histplot(
    df["turns"],
    bins=60,                    
    stat="density",
    color="#b0c4de",
    edgecolor="none",
    alpha=0.6
)

sns.kdeplot(
    df["turns"],
    color="#2f4f4f",
    linewidth=2,
    label="Density (KDE)"
)

plt.axvline(mean_turns, color="red", linestyle="--", linewidth=1.2, alpha=0.6, label=f"Mean = {mean_turns:.2f}")
plt.axvline(median_turns, color="blue", linestyle="--", linewidth=1.2, alpha=0.6, label=f"Median = {median_turns:.2f}")
plt.axvline(mode_turns, color="green", linestyle="--", linewidth=1.2, alpha=0.6, label=f"Mode = {mode_turns}")

plt.title("Chutes and Ladders Turn Distribution", fontsize=14, weight="bold")
plt.xlabel("Number of Turns", fontsize=12)
plt.ylabel("Normalized Frequency (Density)", fontsize=12)
plt.legend(frameon=False, fontsize=10)
plt.grid(axis="y", linestyle=":", alpha=0.5)
plt.tight_layout()
plt.show()

#Ladder Chute Frequency Calculations

ladder_cols = [c for c in df.columns if c.startswith("l_")]
slide_cols  = [c for c in df.columns if c.startswith("s_")]

ladder_totals = df[ladder_cols].sum()
slide_totals  = df[slide_cols].sum()

top_ladder = ladder_totals.idxmax()
top_slide  = slide_totals.idxmax()

ladder_total = int(ladder_totals[top_ladder])
slide_total  = int(slide_totals[top_slide])

ladder_percent = 100 * ladder_total / ladder_totals.sum()
slide_percent  = 100 * slide_total / slide_totals.sum()

print(top_ladder, ladder_total, ladder_percent,
 top_slide,  slide_total,  slide_percent)

#Top 3 turn counts/probs
top3_prob = df["turns"].value_counts(normalize=True).nlargest(5)
print(top3_prob)
top3 = df["turns"].value_counts().nlargest(5)
print(top3)

#create transition matrix 101x101 (0 starting state) (100 gameover absorb state)
transitionmatrix = np.zeros((101, 101), dtype=float)
iter=0
for i in range(0,101):
    for roll in range(1,7):
        iter+=1
        if i+roll>=100:
           transitionmatrix[i][100]+=(1/6)
        else:
            transitionmatrix[i][board[i+roll]]+=(1/6)

#these states will never be acessed technincally
rows_to_zero = [1, 4, 9, 16, 21, 28, 36, 47, 49, 51, 56, 62, 64, 71, 80, 87, 93, 95, 98]
transitionmatrix[rows_to_zero, :] = 0

P = transitionmatrix
Q = P[:100, :100]                
I = np.eye(100)
t = np.linalg.solve(I - Q, np.ones(100))  # expected steps to absorption from each transient state
N = np.linalg.inv(I - Q)
expected_from_0 = float(t[0])
print(expected_from_0) # should be equal to MC sim result 


