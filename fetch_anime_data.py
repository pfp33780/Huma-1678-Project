import requests
import time
import json

def fetch_all_anime_to_json(output_path="anime_all.json", page_size=100):
    # 要打 API 端點，不是網站首頁；首頁會回傳 HTML，json() 會報錯
    base_url = "https://api.animethemes.moe/anime"

    params = {
        "include": "animethemes.song.artists,animethemes.animethemeentries.videos",
        "page[size]": page_size,
    }

    all_anime = []
    next_url = base_url
    request_params = params
    page_count = 0

    try:
        while next_url:
            response = requests.get(next_url, params=request_params, timeout=20)
            response.raise_for_status()

            try:
                data = response.json()
            except json.JSONDecodeError:
                print("API response is not valid JSON.")
                print(f"Status: {response.status_code}")
                print(f"Content-Type: {response.headers.get('Content-Type', 'unknown')}")
                print(f"Body preview: {response.text[:300]}")
                return

            anime_batch = data.get("anime", [])
            all_anime.extend(anime_batch)
            page_count += 1
            print(f"Fetched page {page_count}, anime count: {len(all_anime)}")

            links = data.get("links", {})
            next_url = links.get("next")

            # next URL 已包含 query string，後續不再傳 params
            request_params = None
            time.sleep(0.2)

        with open(output_path, "w", encoding="utf-8") as f:
            json.dump(all_anime, f, ensure_ascii=False, indent=2)

        print(f"Done. Exported {len(all_anime)} anime to {output_path}")

    except requests.exceptions.RequestException as e:
        print(f"Error fetching data: {e}")


def export_anime_op_year_artists(input_path="anime_all.json", output_path="anime_op_year_artists.json"):
    try:
        with open(input_path, "r", encoding="utf-8") as f:
            anime_list = json.load(f)

        simplified = []
        for anime in anime_list:
            anime_name = anime.get("name")
            anime_year = anime.get("year")
            op_items = []

            for theme in anime.get("animethemes", []):
                if theme.get("type") != "OP":
                    continue

                song = theme.get("song") or {}
                op_title = song.get("title")
                artists = [artist.get("name") for artist in song.get("artists", []) if artist.get("name")]

                op_items.append(
                    {
                        "op": op_title,
                        "artist_names": artists if artists else None,
                    }
                )

            if op_items:
                simplified.append(
                    {
                        "anime_name": anime_name,
                        "year": anime_year,
                        "ops": op_items,
                    }
                )

        with open(output_path, "w", encoding="utf-8") as f:
            json.dump(simplified, f, ensure_ascii=False, indent=2)

        print(f"Done. Exported {len(simplified)} anime to {output_path}")

    except FileNotFoundError:
        print(f"Input file not found: {input_path}")
    except json.JSONDecodeError:
        print(f"Input file is not valid JSON: {input_path}")


if __name__ == "__main__":
    # 從既有的 anime_all.json 產生精簡資料
    export_anime_op_year_artists("anime_all.json", "anime_op_year_artists.json")
