import json
import numpy as np
import pandas as pd
from pathlib import Path
def create_period_json(json_dir, year_start, year_end):
    """
    Create a json, have anime created between [year_start, year_end]
    """
    with open(json_dir, "r") as f:
        dt = json.load(f)
    
    lst = []
    for anime in dt:
        if anime["year"] < year_start or anime["year"] > year_end: continue
        lst.append(anime)
    
    with open(Path(json_dir).parent / f"anime_{year_start}_{year_end}.json", "w") as f:
        json.dump(lst, f, sort_keys=True, indent=4)

def create_table(json_dir):
    """
    Return a csv file
    """
    with open(json_dir, "r") as f:
        dt = json.load(f)
    lst = []
    for anime in dt:
        anime_name, year = anime["anime_name"], anime["year"]

        for op in anime["ops"]:
            op_name = op["op"]

            try: 
                for artist in op["artist_names"]:
                    lst.append([year, anime_name, op_name, artist])

            except:
                lst.append([year, anime_name, op_name, "null"])

    pd.DataFrame(lst, columns = ["year", "AnimeName", "OpName", "artist"]).to_csv(Path(json_dir).parent / "anime.csv", index = False)



if __name__ == "__main__":
    # year_start = np.arange(3) * 10 + 1990
    # year_end = np.arange(3) * 10 + 1999
    # for s, e in zip(year_start, year_end):
    #     create_period_json("/shared/project/huma1678/anime_op_year_artists.json", s, e)
    create_table("/shared/project/huma1678/anime_op_year_artists.json")