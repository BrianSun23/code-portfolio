import pandas as pd

# Read audio features
df = pd.read_csv("/Users/briansun/Downloads/audio_features.csv")

import selenium
from selenium.webdriver.support.ui import WebDriverWait
from selenium.webdriver.support import expected_conditions as EC
from selenium.webdriver.common.by import By
from selenium.webdriver.chrome.options import Options
from datetime import datetime
import random
from seleniumwire import webdriver
from selenium_authenticated_proxy import SeleniumAuthenticatedProxy
from selenium.webdriver.chrome.service import Service
import requests
import csv
from selenium.webdriver.common.by import By
from concurrent.futures import ThreadPoolExecutor

# Path to the oculus csvs
file_path = '/Users/briansun/Downloads/finalproxd.csv' 

# List to store the combined strings
combined_list = []

# Read the oculusproxies csv to list of proxies
with open(file_path, 'r') as csv_file:
    csv_reader = csv.reader(csv_file)
    for row in csv_reader:
        # Combine the first four columns with ':'
        if len(row) >= 4:  # Ensure there are at least four columns
            combined_string = f"{row[0]}:{row[1]}@{row[2]}:{row[3]}"
            combined_list.append(combined_string)

#pop header
combined_list.pop(0)
start_time = datetime.now()
#lookup function
def isrclookup(code):
    #random select proxy 
    rand_prox=random.choice(combined_list)
    combined_list.remove(rand_prox)
    proxy = 'http://'+rand_prox
    print(proxy)
    options={
    'proxy': {
        'https': proxy
    }
    }

    chrome_options = Options()
    chrome_options.add_argument("--headless=new")  # Run in headless mode (no browser UI)
    proxy_helper = SeleniumAuthenticatedProxy(proxy_url=proxy)
    proxy_helper.enrich_chrome_options(chrome_options)
    service = Service(executable_path='/Users/briansun/Downloads/chromedriver-mac-arm64/chromedriver')
    chrome_options.add_argument("--incognito")
    chrome_options.add_experimental_option(
        "prefs", {
            # block image loading
            "profile.managed_default_content_settings.images": 2,
        }
    )
    chrome_options.add_experimental_option("excludeSwitches", ["enable-automation"]) 
    chrome_options.add_argument("--disable-blink-features=AutomationControlled") 
    chrome_options.add_experimental_option("useAutomationExtension", False) 
    driver = webdriver.Chrome( seleniumwire_options=options,service=service,options=chrome_options)
    driver.execute_script("Object.defineProperty(navigator, 'webdriver', {get: () => undefined})") 
    print('looking for: '+code)
    url = "https://isrc.soundexchange.com/?tab=%22code%22&isrcCode=%22"+code+"%22"

    try:
# print the HTML of the target webpage
        #print(driver.page_source)
        driver.get(url)
        try:
            print('waiting')
            page_title = driver.title
            print(f"Page title: {page_title}")

            if page_title == "ISRC Search":
                gorb=True
                print('Page Loaded')
            else:
                gorb=False
                print('Loading Failed')
                combined_list.append(rand_prox)
                return(['None','None',code,'TWEAKED'])
            WebDriverWait(driver, 60).until(EC.any_of(EC.visibility_of_element_located((By.TAG_NAME, "table")) , EC.presence_of_element_located((By.XPATH, "//h5[@class='sx-results' and text()='No results found']")) ))
            #WebDriverWait(driver, 6).until(
            #EC.visibility_of_element_located((By.TAG_NAME, "table")) or EC.presence_of_element_located((By.CSS_SELECTOR, "div.table-results[style="display: none;']")))
    # Locate the table element using a CSS selector or XPath
        except Exception as e:
            print('DISPLAY FAILED')
            end_time = datetime.now()
            elapsed_time = end_time - start_time
            print(f'not found{elapsed_time}')
            combined_list.append(rand_prox)
            return(['None','None',code,'FREAKED'])
        print('DISPLAY LOADED')

        table=driver.find_element(By.TAG_NAME, "table")


        #table = driver.find_element(By.TAG_NAME, "table")  # Adjust if you need a more specific selector
        end_time = datetime.now()
        elapsed_time = end_time - start_time
        print(f'Timeout:{elapsed_time}')
        #print(table)
    
    # Optionally, parse and display table content
        rows = table.find_elements(By.TAG_NAME, "tr")
        for row in rows:
            cells = row.find_elements(By.TAG_NAME, "td")
            if cells:
                print('ID FOUND')
                print([cell.text.strip() for cell in cells][6])
                res=([[cell.text.strip() for cell in cells][1],[cell.text.strip() for cell in cells][2],[cell.text.strip() for cell in cells][6],gorb]) 
                combined_list.append(rand_prox)
                return res
        print('NO RESULT')
        combined_list.append(rand_prox)
        return(['None','None',code,gorb])
    except Exception as e:
        print('No connect failed')
        return(['None','None',code,'NETDOWN'])
    finally:
    # Close the browser
        driver.quit()


random_rows = df.sample(n=600)  # `n=10` specifies the number of random rows
print(random_rows)


url_chunks = [random_rows["isrc"][i:i+6].tolist() for i in range(0, len(random_rows), 6)]
print(url_chunks)
all_results=[]
exe_time = datetime.now()
for chunk in url_chunks:
    with ThreadPoolExecutor(max_workers=len(chunk)) as executor:
        results = list(executor.map(isrclookup, chunk)) 
        all_results.extend(results)  # Add to all_results
exed_time = datetime.now()
elapseds_time = exed_time - exe_time
print(elapseds_time)
# Print out all results
for result in all_results:
    print(result)


with open('sfxoutside.csv', mode='w', newline='') as file:
    writer = csv.writer(file)
    writer.writerows(all_results) 